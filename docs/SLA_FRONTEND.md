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

## Unit 4 (this commit)

`@import` resolution + format `println` (muse 60080):

- `@import` paths resolve against the referee stdlib surfaces
  the subset implements: `sa_std/fmt.sai` (format surface),
  `sa_std/io/print.sai` (println surface) and `sa_std/string.sa`
  (string surface — the subset's string builtins are `str_eq`
  and string `println`).  Any other path is a loud error naming
  the path and listing the resolved set; resolution happens
  before any function lowering.  `println`/`format` stay
  name-special builtins with no import gating, matching the
  referee corpus (`14_bool_logic` prints with no imports).
- Format `println`: `println("fmt", args...)` where the format
  is a string literal.  Placeholders are exactly `{}` (the only
  shape in the referee basic corpus: 2530 occurrences), with
  `{{`/`}}` literal-brace escapes; any other placeholder shape
  (`{:?}`, `{0}`, a lone `{`/`}`) and any placeholder/argument
  count mismatch is a loud error.  Arguments are evaluated
  first (referee order), then printed left to right: signed
  integers in decimal (sign-extended to i64, generated
  `@__sla_print_i64` digit recursion — i64 min prints correctly
  via unsigned magnitude), unsigned integers via
  `@__sla_print_u64`, bools as `true`/`false`, strings as their
  bytes.  Float arguments are loudly rejected.
- `println(format("fmt", args...))` lowers identically.
  `format(...)` as a value (let-bound, `str_eq` argument, ...)
  is loudly rejected: computed strings need runtime buffers
  and ownership tracking, a later unit.  Template literals
  likewise stay rejected (referee `94_nested_tpl` needs both).
- Two lowering defects found by the unit-4 full-source corpus
  scan and fixed here: (1) assignments to outer variables
  inside `if` branches or bare blocks were silently dropped
  (branch environments are discarded at the join); branch/block
  entry now pins outer-assigned variables so assignments write
  through to the shared slot, as loop bodies already did.
  (2) Two loop-carried slots initialised from the same source
  register aliased one SA object and trapped UseAfterMove at
  the back-edge merge (demos 429/432); register copies now go
  through a value-preserving op (`add`/`eq`) so every slot
  owns a fresh object.

Verification: `test/test_sla.ml` gains format-println stdout
cases (signed/unsigned edges incl. i32/i64 min and u64 max,
bools, strings, mixed text, escapes, `format(...)` in
`println`), import-resolution cases, the `10_strings` `@test`
shape, negative probes (unresolved/unknown imports, placeholder
mismatches and shapes, `format(...)` as a value, non-literal
format, float argument), and regression cases for the two
lowering fixes.  The referee differential moves to full
sources: 139 of 925 basic demos pass end-to-end (main exit 0,
all `@test` ok), 17 of them with stdout asserted against
referee-pinned values; 345 fail loudly on out-of-subset
constructs and 441 on unresolved imports (`vec.sa` et al.).

## Unit 5 (this commit)

If-expression values + fixed arrays (muse 60277):

- `if`/`else` as a value now also covers string results:
  `let s = if c { "yes" } else { "no" };` copies the chosen
  branch's bytes into a pre-allocated `stack_alloc` buffer with
  a runtime length slot (a borrowed `&const` pointer in a slot
  would trip the SA capability merge; an owned buffer merges
  cleanly).  String `if` values work in `let`/assignment,
  `println` (plain and format), `str_eq` and `len`.  The
  ternary form `c ? a : b` desugars to the same if-expression
  (referee demo 185).  Integer-width coercion follows the
  referee checker: binary operands promote to the wider width
  (signed wins ties), and assignment/return/argument/element
  positions convert integer-to-integer; bool is never coerced.
- Fixed arrays `[T; N]` over integer/bool elements: literals
  `[3, 1, 4, 1, 5]` (integer literals infer `int`/i64, the
  referee's inference), repeat literals `[v; N]`, annotated
  bindings, index read/write (including compound `a[i] += v`),
  `len(a)`, and `[T; N]` parameters.  An array value is a
  `stack_alloc` home; elements sit at `home + i * stride` with
  the element's own width as stride — so `[i32; N]` behaves as
  the referee corpus asserts (the referee's own stride defect,
  POTENTIAL_ISSUES #1, is referee-side).  Semantics pinned by
  the corpus: array parameters are caller-visible mutable
  references (127_arr_swap: callee writes are seen by the
  caller; SA `ptr` parameter to the caller's home); whole-array
  `let`/assignment copies element-wise (value semantics for
  locals); dynamic out-of-bounds reads yield 0 (137_oob_zero)
  and out-of-bounds writes panic with code 87 (the referee
  index-assign path's code), both via an `ult` bounds check;
  array `==`/`!=` is home-pointer identity (167_arr_identity).
  `len` also accepts strings (compile-time or slot length).
- Still loudly rejected: nested arrays, float/string elements,
  array return values, slices `a[lo..hi]`, indexing non-arrays
  (including strings), arrays in `{}`, `for` over arrays, and
  empty literals without an annotation.

Verification: `test/test_sla.ml` gains the 06/08 corpus shapes,
string-if and ternary cases, array semantics cases (runtime
index loops, OOB read-zero / write-panic-87, parameter
mutation, copy independence, identity, i8/i32 wrap and
sign-extension, repeat/empty/if-valued arrays) and negative
probes.  The referee differential: 396 of 925 basic demos pass
end-to-end (unit 4: 139), 29 of them with stdout asserted
against referee-pinned values (06/08/17/28/123/124/127/131/
137/150/167/185 join arm A); 529 fail loudly on out-of-subset
constructs or unresolved imports, 0 test-fail.

## Unit 6 — structs, enums, impl, match, switch (muse 60408)

- Struct declarations with named fields (integer/bool/`ptr`
  string/fixed-array/struct/enum field types); literals with
  full-field checking (missing/duplicate/unknown fields rejected
  loudly), any field order, optional commas, and the referee
  update form `S { x: v, ..base }`.
- Field reads and writes through nested paths
  (`a.b.c = v`, `a.b[i] = v`, compound assignment), with the
  unit-5 width wrapping applied per field; writes to temporaries
  (`mk().x = v`) rejected loudly.
- Value semantics everywhere: `let`/assignment/parameters/returns
  copy the whole aggregate (demo 182), unlike array parameters
  which stay caller-visible (127). Aggregate returns use a
  caller-allocated out-parameter home, so no stack pointer
  escapes. String fields store the ptr+len pair and read back
  through `len`/`str_eq`/format `println` (132).
- `impl` blocks: value-`self` methods (copy in, new value out)
  and associated functions `S::new(...)` for structs and enums;
  method names are per-type.
- Enums: unit variants with explicit discriminants (referee
  rules: only fieldless variants take explicit values, negatives
  allowed, auto-increment = previous + 1, duplicates rejected),
  struct-payload variants `V { x: i32 }`, tuple-payload variants
  `V(T, ...)`; construction via `E::V` forms.
- `match` as expression and statement: variant patterns with
  payload bindings (subset allowed, binding names are field
  names), guards, `_` wildcard; exhaustiveness is checked
  (guarded arms do not cover), unreachable arms rejected.
  `switch` over integers and enum discriminants with a required
  `default` and duplicate-pattern rejection.
- Layout: aggregates live in `stack_alloc` homes like arrays;
  natural field alignment (string field = 16-byte ptr+len);
  enums carry an i64 discriminant at offset 0 with the payload
  area sized by the largest variant.
- Loudly rejected still: generics, tuple/opaque structs,
  unions, trait impls, `&self`/`^self`, `Option`/`Result`
  constructors and patterns, tuple expressions and `.0`
  access, arrays of structs/enums, extern aggregate
  parameters/returns, recursive aggregates, enum/struct
  arithmetic (including enum `==`), switch as a value.
- Tests: `test/test_sla.ml` unit-6 section (81 cases);
  referee differential (`sla-differential-unit6.py`): 55 core
  demos stdout-asserted, 374 wide, lexer arm, negative probes,
  plus referee `tests/` enum-discriminant and struct-update
  cases verbatim (498 checks); full-corpus scan 429/925 pass
  (unit 5: 396), 0 test-failures.

## Unit 7 — computed strings (muse 60498)

- `format(fmt, args...)` is a value: it builds a computed
  string in a `stack_alloc` buffer sized by the runtime
  length (text pieces immediate, integer decimal lengths from
  generated `__sla_i64_len`/`__sla_u64_len` helpers, string
  lengths from the operands), then fills it left to right
  (`__sla_write_i64`/`__sla_write_u64`/`__sla_write_bool`/
  `__sla_copy_bytes`). Arguments evaluate first, in referee
  order. The format string must still be a literal; `{}` holes
  over int/bool/string arguments; floats, arrays and
  aggregates in holes stay loudly rejected. `println(format(...))`
  keeps the direct print path.
- Template literals desugar to `format(...)` in the parser,
  mirroring the referee: `` `sum=${x + y}` `` becomes
  `format("sum={}", x + y)`; `\${` and `` \` `` resolve in the
  parser, other escapes follow string rules, literal braces
  are doubled for the synthesized format string, and a
  template without interpolation degrades to a plain string
  literal. Nested templates work through the same path.
- `+` over two strings concatenates (the referee `str_concat`
  surface); string+non-string is a loud error.
- String parameters (`string`, `String` and `ptr` spellings):
  a borrowed ptr plus a hidden `u64` length parameter.
  String returns travel through a caller-allocated
  (ptr, len) pair home passed first, like aggregate
  out-homes, so `len(get())`, `str_eq(get(), ...)` and
  `return format(...)` all work (148/69/175).
- Ownership: a computed string is a frame-local buffer
  (ptr + runtime length slot, the same shape as `if`/`match`
  string values). Bytes that must outlive the frame — stored
  into an aggregate field or returned — are copied to a heap
  `alloc` first, unless already durable (`@const` literals,
  string parameters, earlier heap copies). Let-binding
  aliases the buffer, matching literal behaviour.
  `if`/`match` branches ending in computed strings size their
  copy buffer from the static maximum (text + 20 per integer
  hole + 5 per bool + string-argument maxima); a branch whose
  maximum is not statically computable (e.g. a format over a
  string parameter, or a string-returning call) stays loudly
  rejected in branch position.
- Imports: `sa_std/string_format.sa` and `sa_std/core/slice.sa`
  resolve (the format and `len` surfaces); unsupported symbols
  still reject at their use sites.
- Still loudly rejected: string indexing, float format
  arguments, computed strings as `switch`/`match`
  scrutinees, extern string parameters/returns (the ptr+len
  pair has no extern surface), string-returning `main`,
  string assignment inside loops (pre-existing subset rule).
- Tests: `test/test_sla.ml` unit-7 section (50 cases);
  referee differential (`sla-differential-unit7.py`): 57 core
  basic demos + 2 rosetta demos stdout-asserted, 374 wide,
  lexer arm, negative probes, referee `tests/` cases
  (500 checks); full-corpus scan 431/925 pass (unit 6: 429),
  0 test-failures. `94_nested_tpl`, `148_call_len`,
  `69_serializer` and `175_thiserror_macro_derive` flip to
  full passes.

## Unit 8: `Vec` surface and top-level `const` (2026-12-17)

- `Vec<T>` types in annotations, parameters, returns, `impl`
  blocks and generic arguments (`Vec<Vec<i32>>` parses: the
  lexer emits one `>>` token, the parser splits it back into
  two closers). Elements: integer/bool prims, structs, enums
  and nested `Vec`s; `Vec<string>`/`Vec<f64>` stay loudly
  rejected, as do `Vec` struct fields and `Vec` array
  elements.
- Home layout: a 24-byte triple (buffer ptr, len, cap) in a
  `stack_alloc` home, elements in a heap `alloc` buffer.
  `Vec::new()` (element type from the expected type, or
  inferred from later `push`es and element uses in the same
  scope — unit21 d23: an unannotated `Vec::new()` stays a
  placeholder until a push or use pins the element type,
  conflicting push widths are a loud type error, and a
  never-pinned placeholder is still a loud inference error),
  `push` (grow to `max(4, 2*cap)`, element deep-copied in),
  `pop().unwrap()` (fused: empty pops trap `panic(17)`,
  mirroring the referee's `Option::unwrap` lowering; a bare
  `pop()` Option value stays loudly rejected), indexing read
  (out-of-bounds traps `panic(32)` — unlike fixed arrays,
  which read 0) and write (out-of-bounds traps `panic(87)`),
  `len(...)`/`is_empty()`/`contains(x)`, method calls and
  field writes through elements (`v[i].m()`, `v[i].f = x`,
  `v[i].push(x)`).
- Value semantics: assignment, parameter passing, returns
  and `push` deep-copy (buffer plus nested Vec elements), so
  no aliasing is observable; `let b = a; b.push(x)` leaves
  `a` unchanged, and `a = Vec::new()` rebinds a fresh empty
  home (121). `==`/`!=` compare contents (length, then
  elements; struct elements compare scalar fields), matching
  the referee's RESULT-VEC-EQ; enum-element equality stays
  loudly rejected. Traps verified against the referee
  `codegen.zig` lowerings.
- Top-level `const NAME: ty = expr;` (optional `pub`):
  integer/bool/string consts fold at compile time with
  referee-width wrapping; a const may reference earlier
  consts only; uses inline the folded value (strings keep
  the `@const` surface). Consts work as `switch` case labels
  (153), including negated integer consts; assigning to a
  const is a loud error; a local `let` shadows a const.
  Float/array/struct consts stay loudly rejected (133/136
  wait for the float and const-array surfaces).
- `as` casts between integer/bool prims (the corpus
  `len(...) as i32` shape, 09/103); float/string casts stay
  loudly rejected.
- Switch: bool scrutinees with `true`/`false` arms (166),
  and a diverging switch (all arms return) as a function
  tail (88).
- Imports: `sa_std/vec.sa` resolves.
- Tests: `test/test_sla.ml` unit-8 section (57 cases);
  referee differential (`sla-differential-unit8.py`): 77
  core basic demos + 2 rosetta demos stdout-asserted, 790
  wide, lexer arm, negative probes, referee `tests/` cases
  (952 checks); full-corpus scan 867/925 pass (unit 7:
  431), 0 test-failures, 0 regressions. The Vec demos
  (09/103/112/121/141/154/201/223/229/240/246/248/249/250/
  271/272), `153_case_const`, `176_shift_varcount`,
  `88_grade` and `166_switch_bool` flip to full passes; the
  scan jump is mostly the `sa_std/vec.sa` import resolution
  unblocking demos that were already inside the subset.
- Still loudly rejected: `Vec::with_capacity`, `clear()`
  and other unlisted methods, move/borrow parameters
  (`^name`, the remaining sort demos), closures, generics,
  `Option`/`Result` values, map/btree/hash imports, string
  switch and string ordering, float arithmetic, array
  returns, const arrays, unsuffixed literals that overflow
  the expected integer width (128/168/171/177/198).

## Unit 9 — float surface (muse 60839)

- `f64` joins the scalar surface end to end: literals
  (including exponent forms), annotated/inferred locals,
  assignment and compound assignment, parameters and
  returns, `if`/ternary value merge, and fixed-array
  elements (stride 8; out-of-bounds reads yield `0.0`).
  `f32` stays loudly rejected (the SA float ops are f64;
  no corpus demand).
- Arithmetic: `+ - * /` lower to `fadd/fsub/fmul/fdiv`;
  unary minus to `fneg` (literal negation folds). Division
  by zero follows IEEE (`1.0/0.0` is `inf`, `0.0/0.0` is
  NaN), matching the referee. Remainder, bit operations,
  and shifts on floats reject loudly. Mixed int/float
  arithmetic and comparisons reject loudly (the referee's
  typesEqual keeps int and float apart; an explicit cast
  is required), as do integer literals in float positions
  and vice versa.
- Comparisons: `== != < <= > >=` lower to `fcmp_*` with
  IEEE semantics (NaN compares unequal to everything,
  itself included).
- Casts: int→f64 via `sitofp`/`uitofp` (by source
  signedness); f64→int via `fptosi` to i64 then `trunc`
  (the interpreter's fptosi masks without sign extension,
  while `trunc` sign-extends signed targets in both
  backends, so narrow signed results keep their sign).
  Float→bool and bool→float casts reject loudly.
- Consts: `const PI: f64 = 3.14159;` — float const
  expressions fold literals and `+ - * /` over earlier
  float consts in host double arithmetic (IEEE-identical
  to the runtime ops), plus numeric casts both ways;
  bool consts fold float comparisons. Mixed int/float
  const arithmetic rejects loudly.
- Formatting: `{}` accepts f64 in `println`, `format(...)`
  values, and templates, rendered through the runtime's
  `sa_fmt_f64_shortest_into` extern — the same shortest
  round-trip surface the referee codegen emits
  (`@sa_fmt_f64_shortest`), so `4.5` prints `4.5`, `10.0`
  prints `10.0`, `0.1+0.2` prints `0.30000000000000004`,
  and inf/NaN print `inf`/`-inf`/`nan`.
- Copies route through `fmul 1.0` (exact, preserves -0.0);
  float slots initialise with `0.0` so both backends type
  them f64.
- Tests: `test/test_sla.ml` unit-9 section (49 cases,
  including NaN/inf/precision boundaries and the
  fptosi-sign pin); referee differential
  (`sla-differential-unit9.py`): 90 core basic demos + 2
  rosetta demos stdout-asserted (the 13 float demos 90,
  100, 108, 109, 110, 125, 130, 133, 188, 194, 205, 216,
  239 join Arm A; 110 pins the bare-f64 print `4,4.5`),
  790 wide, lexer arm, negative probes (984 checks);
  full-corpus scan 880/925 pass (unit 8: 867, +13 exactly
  the float targets), 0 test-failures, 0 regressions.
- Still loudly rejected: `f32`, `Vec<f64>`, float
  struct/enum fields, float switch/match scrutinees,
  float methods, float remainder/bitops, string
  ordering/switch, move/borrow parameters (`^name`),
  closures, generics, `Option`/`Result` values, map/
  btree/hash imports, array returns, const arrays,
  unsuffixed literals that overflow the expected integer
  width (128/168/171/177/198).

## Unit 10 — maps and sets (muse 60934)

- The std collection imports resolve: `sa_std/hashmap.sa`,
  `sa_std/btree_map.sa`, `sa_std/hashset.sa`,
  `sa_std/btree_set.sa`, and `sa_std/core/option.sa` (the
  `copied`/`unwrap_or*` chain surface).  Four concrete
  collection types land, without generics: `HashMap<K,
  i32>`, `BTreeMap<K, i32>`, `HashSet<K>`, `BTreeSet<K>`
  with `K` either `str` or `i32` (hash collections only;
  B-tree `i32` keys reject loudly at key-type resolution,
  mirroring the referee's #30/#16 gates).  Map values are
  `i32` only.  The key type is inferred from the first
  `insert`/`get`/`contains_key`/`contains` use (generic
  annotations stay rejected); a later use with the other
  key type rejects loudly.
- Surface: `HashMap::new()` / `BTreeMap::new()` /
  `HashSet::new()` / `BTreeSet::new()`, `insert` (maps
  overwrite in place; sets deduplicate and return whether
  the element was newly inserted, per referee
  `test_unit_sets`), the fused
  `get(k).copied().unwrap_or_default()` / `.unwrap_or(v)`
  chains (a missing key is `None`, never a trap — referee
  `MAP_TRY_GET`), `contains_key`, `contains`, `clear`,
  and both `len(m)` and `m.len()` (referee
  `test_unit_p0_hashmap_len`).  Bare `get`/`copied` values
  reject loudly (the generic `Option` surface is not
  modelled), as do `remove`, `keys`/`values`, iteration,
  indexing, equality, formatting, string values, and
  map/set parameters, returns, and fields (generic
  annotations are outside the subset).
- Representation: the Vec home shape (24-byte
  `stack_alloc` home over a heap entry buffer, growth
  max(4, 2*cap)) with entries in insertion order found by
  linear scan — no iteration surface is exposed, so hash
  vs B-tree ordering is unobservable.  String keys are
  copied into fresh heap allocations on insert (a stored
  key never aliases the caller's buffer) and compared
  through `__sla_str_eq`.  Value semantics at every
  binding boundary (deep copy with re-copied string keys);
  `m = HashMap::new()` is the clear-by-rebind shape.
- Tests: `test/test_sla.ml` unit-10 section (47 cases,
  including growth loops, computed-string keys, copy
  semantics, and the B-tree integer-key gates); referee
  differential (`sla-differential-unit10.py`): the 10
  collection demos (101, 102, 105, 191, 217, 222, 266,
  268, 269, 273) join Arm A stdout-asserted, referee
  `tests/` map/set cases run verbatim in Arm E (get
  chains, map clear, tailcall get-copied, sets smoke
  pass; keys/remove/generic-Option cases stay loud);
  full-corpus scan 890/925 pass (unit 9: 880, +10 exactly
  the collection targets), 0 test-failures, 0 regressions.
- Still loudly rejected: move/borrow parameters
  (`^name`, 7 demos), closures (6), generics and generic
  `Option`/`Result` values (7), unsuffixed literals that
  overflow `i32` (5), array returns (3), string switch
  patterns (2), string comparison, const arrays, string
  arrays, `|=` and chained assignment (5 singletons) —
  35 fail-loud demos remain.

## Unit 11 — borrow parameters and array returns (muse 61062)

- Borrow parameters `^name: T` for arrays, structs, enums,
  `Vec`, and strings.  A borrow parameter receives the
  caller's home pointer without the entry copy plain
  aggregate/Vec parameters make (unit 6/8 value semantics),
  so writes through it are caller-visible — the shape the
  referee corpus uses for in-place sorts (`fn sort5(^a:
  [int; 5])`, demos 16/36/38/60/65/70/98, cf. referee
  `tests/test_unit_arrays.sla` `fill_zero`).  Plain array
  parameters were already caller-visible references
  (demo 127); borrow parameters extend the same aliasing
  to aggregates and Vec.
- Call sites pass `^place` (a variable or field path); a
  borrow parameter of the current function may be passed
  onward plainly (already borrow-typed, referee
  `type_checker.zig` call-arg rules).  A `^` argument
  against a plain parameter is a referee `TypeMismatch`
  and is rejected loudly here; a plain local against a
  borrow parameter must be written `^place`.  Borrow
  parameters of scalar types, `&name` parameters, `&self`/
  `^self` receivers, extern borrow parameters, and borrow
  expressions outside call-argument position stay loudly
  rejected.  Borrow-conflict and use-after-move checking
  is not modelled (the subset accepts some programs the
  referee checker rejects on borrow discipline alone).
- Array return values: `fn f() -> [T; N]` copies out
  through a caller-allocated out-home, the same channel
  aggregate and Vec returns use; `return a` where `a` is a
  borrow parameter copies the (already caller-visible)
  contents out, so the result binding does not alias the
  caller's array.  Array-returning calls lower to their
  out-home everywhere an array value is read (indexing,
  arguments, bindings).  An array-returning `main` and
  extern array returns stay loudly rejected.
- A trailing match/switch/if statement whose arms
  produce values is the function's return value (referee
  `tests/test_unit_enum_match.sla` `pick_value`); a
  trailing statement that diverges on its own keeps the
  statement path.
- Tests: `test/test_sla.ml` unit-11 section (31 cases:
  caller-visible borrow writes for arrays/structs/Vec,
  plain-parameter copy contrasts, borrow onward passing,
  field places, array-return forms, trailing-match
  returns, and the borrow mismatch negatives); referee
  differential (`sla-differential-unit11.py`): the 7
  borrow demos and the 3 array-return demos (19, 289,
  316) join Arm A stdout-asserted, referee
  `test_unit_enum_match` flips to passing in Arm E, the
  unit-7 `neg_array_return` probe retires; full-corpus
  scan 900/925 pass (unit 10: 890, +10 exactly the
  borrow and array-return targets), 0 test-failures,
  0 regressions.
- Still loudly rejected: closures (6), generics and
  generic `Option`/`Result` values (7), unsuffixed
  literals that overflow `i32` (5), string switch
  patterns (2), string comparison, const arrays, string
  arrays, `|=` and chained assignment (5 singletons),
  scalar borrow parameters, `&` parameters — 25
  fail-loud demos remain.

## Unit 12 — closures (muse 61175)

- Closure literals `|params| body` and `|| body` with an
  expression body, mirroring the referee parser
  (`parseClosureLiteral`; block bodies do not parse there
  and reject loudly here).  Parameters are `name` or
  `name: ty`; annotations and inferred parameter types are
  limited to integer/bool/`f64`/string scalars, with
  unannotated parameters taking the argument's type
  (integer literals default to `i32`).
- A closure may only be bound with `let` (including the
  referee's `^` move marker on the literal and plain
  `let g = f` aliases, referee `test_unit_closure_alias`
  / `test_unit_lxxv_let_closure_in_test`) or called
  directly (`(|x: int| x * 2)(21)`, referee #13).
  Closures are not first-class in this subset: passing,
  returning, storing, formatting, or otherwise using a
  closure as a value rejects loudly, as do closure
  reassignment and annotated closure bindings.
- Calls inline the body at the call site, mirroring the
  referee's `genClosureCall`: arguments evaluate in the
  caller's environment, parameters bind to fresh slots,
  and the body lowers over the definition-point
  environment.  Scalar captures are pinned at the
  definition point, so a closure observes assignments
  made after its binding (and assignments the body makes
  to captured scalars write through); array/aggregate/
  Vec/map captures go through their fixed homes.  String
  captures keep their definition-point text (string
  assignment rebinds rather than writing a slot; the
  corpus does not reassign captured strings).  Results
  are integer/bool/`f64`/string/void; aggregate, array,
  Vec, map/set, and closure results reject loudly.
  Inline expansion is capped at depth 64.  The referee's
  once/move closure discipline is not modelled beyond
  accepting the `^` marker.
- The parser also accepts the referee corpus's trailing
  `};` after function declarations (rosetta demos).
- Tests: `test/test_sla.ml` unit-12 section (34 cases:
  scalar/array captures with later-assignment visibility,
  zero/multi/unannotated parameters, string and float
  closures, aliases and move markers, nested IIFEs,
  closure-calling-closure, loop captures, captured
  assignment, and the first-class-use negatives);
  referee differential (`sla-differential-unit12.py`):
  the 6 closure demos (20, 57, 77, 99, 164, 206) join
  Arm A stdout-asserted, rosetta `08_closures` joins the
  rosetta arm (stdout `15`, main exit 15), referee
  `tests/` closure cases run verbatim in Arm E
  (`test_unit_closures`, `test_unit_iife_direct`,
  `test_unit_closure_alias`,
  `test_unit_lxxv_let_closure_in_test` pass); full-corpus
  scan 906/925 pass (unit 11: 900, +6 exactly the
  closure targets), 0 test-failures, 0 regressions.
- Still loudly rejected: generics and generic
  `Option`/`Result` values (7), unsuffixed literals that
  overflow `i32` (5), string switch patterns (2), string
  comparison, const arrays, string arrays, `|=` and
  chained assignment (5 singletons), first-class closure
  values, scalar borrow parameters, `&` parameters — 19
  fail-loud demos remain.

## Unit 13 — generics and `Option` (muse 61256)

- Subset (muse 61262): generic functions, generic structs,
  and the generic `Option<T>` core surface. `Result<T, E>`
  stays out (a later unit): `Result` types, `Ok`/`Err`
  constructors, and `Ok`/`Err` patterns still reject
  loudly, naming the later unit.
- Monomorphization (`lib/sla/sla_mono.ml`, run before
  lowering): `Option<T>` becomes a synthetic enum
  `__sla_opt_<payload>` with variants `None` = 0 and
  `Some(T)` = 1 (the SA stdlib tag order); `Some(v)` /
  `None` / `Option::Some(v)` / `Option::None` and
  `Some`/`None` patterns rewrite to that enum's literals
  and patterns. Generic structs and generic functions
  instantiate per type-argument tuple (`Box__i64`,
  `id__i64`); explicit `id<int>(5)` uses the written
  arguments, bare `id(7)` infers them by unifying
  parameter types against argument types (unsuffixed
  integer literals infer as `i32`, matching lowering).
  `None`/`Some` arguments to generic calls are deferred
  until sibling arguments bind the variables they
  mention. Uninstantiated generic templates still get an
  identity-substitution validation pass, so undefined
  variables and undeclared types inside them reject
  loudly instead of being silently dropped. A user
  `struct Option<T>` (the referee's generics test shape)
  shadows the builtin: `Option<T>` then parses as that
  struct's instantiation, and `Some`/`None` constructors
  reject loudly. Payloads that the existing layout rules
  exclude (`Vec`, `f64`, map/set, closure fields) keep
  their loud layout errors.
- `Option` methods (lowered against the synthetic enum,
  mirroring the SA stdlib `OPTION_*` macros):
  `is_some`/`is_none` compare the tag; `unwrap` panics
  17 on `None` (the referee's `OPTION_UNWRAP` panic);
  `unwrap_or` evaluates its default eagerly (the macro
  binds it first); `unwrap_or_else` expands its closure
  only on the `None` edge; `map`/`and_then` expand their
  closure only on the `Some` edge with the payload bound
  to the parameter. Any other `Option` method (`expect`,
  `copied`, `unwrap_or_default`, ...) rejects loudly and
  lists the supported surface.
- `None` without an expected type rejects loudly
  (annotate the binding); `Some(v)` without one infers
  the payload from `v`. Generic enums, generic
  impls/methods, generic extern fns, optional chaining
  (`?.`, `??`), and type arguments on non-generic names
  reject loudly.
- Tests: `test/test_sla.ml` unit-13 section (50 cases:
  Option match/predicates/unwrap family with struct,
  string, bool and nested payloads, match guards and
  void arms, `map`/`and_then`/`unwrap_or_else`, the
  referee's direct Option tests, `unwrap`-on-`None`
  panic 17, generic fns explicit/inferred/recursive/
  nested, generic structs incl. `Option` fields and a
  user `struct Option<T>`, and the negative probes);
  referee differential (`sla-differential-unit13.py`):
  the 5 target demos (15, 104, 190, 221, 274) join Arm A
  stdout-asserted, referee `test_unit_option_direct`,
  `test_unit_option_methods`, and `test_unit_generics`
  run verbatim in Arm E; `test_unit_option_match` stays
  out of Arm E because its `Result` half imports
  `result.sa` (the Option guard/void-arm shapes are
  pinned by unit-13 `test_sla` cases instead).
- Still loudly rejected: `Result` values (2 demos),
  unsuffixed literals that overflow `i32` (5), string
  switch patterns (2), string comparison, const arrays,
  string arrays, `|=` and chained assignment (5
  singletons), first-class closure values, scalar borrow
  parameters, `&` parameters.

## Unit 14 — `Result` via monomorphization (muse 61397)

- `Result<T, E>` joins the unit-13 monomorphization: it
  becomes a synthetic enum `__sla_res_<T>__<E>` with
  variants `Ok(T)` = 0 and `Err(E)` = 1 (the SA stdlib tag
  order), so `Result` values reuse the enum layout, match
  machinery, and value semantics unchanged. A user type
  named `Result` (struct or enum) shadows the builtin:
  `Result<T, E>` then instantiates that type, and the
  `Ok`/`Err` constructors reject loudly.
- Constructors `Ok(v)` / `Err(v)` and `Result::Ok(v)` /
  `Result::Err(v)` (exactly one argument; a payload-less
  `Ok` is a loud error), and match patterns `Ok(v)` /
  `Err(v)` / `Result::Ok(v)` / `Result::Err(v)` with
  exactly one payload binding (or `_`). Construction is
  expected-type driven, like `None`: `Ok(v)` with no
  expected `Result` type rejects loudly, naming the side
  that cannot be inferred ("cannot infer the error type
  of Ok(...)"); `Ok(v)` where a non-`Result` type is
  expected rejects likewise. `Ok`/`Err` arguments to
  generic calls are deferred until sibling arguments bind
  the variables they mention, as `Some`/`None` are.
  Patterns on a non-`Result` scrutinee reject loudly.
- Methods (lowered against the synthetic enum, mirroring
  the SA stdlib `RESULT_*` macros): `is_ok`/`is_err`
  compare the tag; `unwrap` panics 17 on `Err` (the
  referee's `RESULT_UNWRAP` panic); `unwrap_or` evaluates
  its default eagerly (the macro binds it first). Any
  other `Result` method (`map`, `and_then`, `expect`,
  `unwrap_err`, ...) rejects loudly and lists the
  supported surface. Payloads follow the enum layout
  rules: integer/bool/string/struct/enum/array payloads
  work (string payloads travel as the ptr+len pair);
  `Vec`, `f64`, and map/set payloads keep their loud
  layout errors.
- Imports: `sa_std/core/result.sa` resolves.
- Tests: `test/test_sla.ml` unit-14 section (17 cases:
  the 192/267 referee shapes, the referee direct tests,
  match and associated-form constructors/patterns,
  struct and string payloads, reassignment, a `Result`
  struct field, `Option<Result<...>>` nesting,
  `unwrap`-on-`Err` panic 17, and the inference/arity/
  method/pattern negatives); referee differential
  (`sla-differential-unit14.py`, 1102 checks): demos
  `192_result_basic` (stdout `3,false`) and
  `267_result_or` (stdout `3,9,1`) join Arm A
  stdout-asserted, referee `test_unit_result_direct`
  flips to passing in Arm E; full-corpus scan 913/925
  pass (unit 13: 911, +2 exactly the Result targets),
  0 test-failures, 0 regressions.
- Still loudly rejected: unsuffixed literals that
  overflow `i32` (5 demos), string switch patterns (2),
  string comparison, const arrays, string arrays, `|=`
  and chained assignment (5 singletons), `Result`
  methods beyond `is_ok`/`is_err`/`unwrap`/`unwrap_or`,
  first-class closure values, scalar borrow parameters,
  `&` parameters — 12 fail-loud demos remain.

## Unit 15 — string switch (muse 61565)

- `switch` over strings: string-literal arms dispatch
  through the generated `@__sla_str_eq` helper (the
  unit-2 string equality surface), comparing the
  scrutinee's (ptr, len) — taken once — against each
  arm's literal in order. The scrutinee must be a
  string literal or a bound string variable (including
  string parameters); computed scrutinees (`format(...)`,
  concatenation, string-returning calls) stay loudly
  rejected.
- The existing switch discipline carries over: exactly
  one `default` arm is required, duplicate string arms
  reject loudly, and loop-carried variables assigned in
  arm bodies are pinned before dispatch. Pattern kinds
  must match the scrutinee: a string pattern against a
  non-string scrutinee and a non-string pattern against
  a string scrutinee both reject loudly. String switch
  is a statement form like integer switch, including
  the all-arms-diverge function-tail shape.
- Tests: `test/test_sla.ml` gains 5 string-switch cases
  in the unit-6 section (literal scrutinee, bound
  scrutinee through a string parameter, duplicate-arm
  and both pattern/scrutinee mismatch negatives);
  referee differential (`sla-differential-unit15.py`,
  1106 checks): demos `126_str_switch` (stdout `1,0`)
  and `180_swbind_str` (stdout `2,9`) join Arm A
  stdout-asserted, and the unit-6 `neg_switch_string`
  probe retires in favour of duplicate-arm and
  mismatch probes; full-corpus scan 915/925 pass
  (unit 14: 913, +2 exactly the string-switch targets),
  0 test-failures, 0 regressions.
- Still loudly rejected: unsuffixed literals that
  overflow `i32` (5 demos), string comparison, const
  arrays, string arrays, `|=` and chained assignment
  (5 singletons), computed string switch scrutinees,
  string `match` scrutinees/patterns, first-class
  closure values, scalar borrow parameters, `&`
  parameters — 10 fail-loud demos remain.

## Unit 16 — integer literals beyond i32 (muse 61653)

- Literal typing is value-aware. An unsuffixed integer
  literal that fits `i32` stays unanchored, so existing
  `i32` contexts keep their typing; one past `i32` range
  anchors as `i64`, matching the referee, whose parser
  reads literals as `i64`. A suffixed literal keeps its
  written type, and a suffixed value past that type
  still rejects loudly.
- At an `i32`-expected position (annotated binding,
  argument, return, element), a past-`i32` literal
  widens to `i64` and is then coerced by the existing
  integer conversion, truncating into the `i32` slot:
  `let x: i32 = 2147483648;` binds `-2147483648`. This
  follows the referee checker, whose `typesEqual` treats
  integer widths as interchangeable and performs no
  literal range check. Narrower expectations keep their
  type, so `let x: i8 = 200;` still rejects loudly
  ("does not fit in i8"). A magnitude past `i64` range
  rejects as out of range, matching the referee
  parser's `i64` parse bound (decimal magnitudes are
  bounded by u64 max, hex by 16 digits, before the
  `i64` fit check). Unary minus folds into the literal
  for range purposes, so `-2147483648` stays `i32` and
  `-2147483649` is `i64`.
- Unanchored literal arithmetic and comparisons take
  the `i64` literal type: `2147483647 + 1` is
  `2147483648`, `1 << 31` is a positive 64-bit value,
  `1 << 33` is `8589934592`. Anchored `i32` arithmetic
  keeps its `i32` wrap. Bare literal tails of `if`/
  `match` value slots widen to `i64` when any tail is
  past `i32`. Monomorphization inference agrees: an
  unsuffixed past-`i32` literal infers as `i64` for
  generic type-argument unification.
- Tests: `test/test_sla.ml` unit-16 section (8 cases:
  shift/add/hex/negative past-`i32` values, the
  `i32`-annotated truncation, and suffixed-overflow,
  past-`i64`, and `i8`-expectation negatives); referee
  differential (`sla-differential-unit16.py`, 1113
  checks): the 5 target demos (128, 168, 171, 177, 198)
  join Arm A stdout-asserted, plus an accept probe for
  the `i32`-annotated truncation and a past-`i64`
  negative; full-corpus scan 920/925 pass (unit 15:
  915, +5 exactly the big-literal targets),
  0 test-failures, 0 regressions.
- Still loudly rejected: string comparison, const
  arrays, string arrays, `|=` and chained assignment
  (the 5 remaining singletons), suffixed literal
  overflow, past-`i64` magnitudes, narrower-expectation
  overflow, first-class closure values, scalar borrow
  parameters, `&` parameters — 5 fail-loud demos
  remain.

## Unit 17 — the remaining five singletons (muse 61784)

- Bitwise compound assignment: `|=` and `&=` join the
  compound set (`+= -= *= /= %= |= &=`), over the
  existing place machinery (variables, index and field
  places). Float and bool targets reject loudly
  (`x |= 2` on an `f64` or a bool is an error, not a
  coercion). `^=`, `<<=` and `>>=` are not in the
  grammar.
- Chained assignment: plain-`=` chains are
  right-associative and evaluate the value once into a
  temporary, then assign right-to-left (`a = b = 5`,
  `a[0] = b = 7`), mirroring the referee parser. Every
  target must be a place (variable, index, or field
  path); a non-place mid-chain target rejects loudly,
  and compound operators cannot appear inside a chain
  (`a = b += 1` rejects).
- Const arrays: `const A: [T; N] = ...` over integer/
  bool/string/`f64` elements, from an array literal, a
  repeat literal, or an earlier array const; element
  expressions are const expressions (earlier scalar
  consts may be referenced, e.g. `[K + 1; 3]`), and the
  element count must match the declared length. Each
  use materialises a fresh home, like an array literal,
  so consts keep value semantics: `let b = A; b[0] = 1;`
  writes the copy, never the const. A place rooted at
  a const (`A[0] = 9`) rejects loudly. Indexing,
  `len(A)`, and cross-function use work as for local
  arrays.
- String arrays: `[string; N]` elements are 16-byte
  ptr+len slots (stride 16), like string struct fields.
  Storing a frame-local computed string heap-copies its
  bytes first, so an escaping array cannot dangle;
  stored elements are durable by construction. Element
  reads register their length for `str_eq`/`len`/
  format use; an out-of-bounds read yields the empty
  string (the string form of the numeric read-0 rule),
  and out-of-bounds writes keep the array panic-87
  path. Whole-array copies copy the pairs, so copies
  are independent. `Vec<string>` stays loudly
  rejected, as do nested arrays and arrays of
  structs/enums.
- String relational comparison: `< <= > >=` over two
  strings lower through a generated `@__sla_str_cmp`
  helper returning -1/0/1 (lexicographic byte order,
  unsigned byte comparison, a proper prefix compares
  smaller), tested against zero. Operands are any
  string operands (literals, variables, fields, array
  elements, computed strings). `==`/`!=` on strings
  stay rejected with a pointer to `str_eq`, and
  comparing a string with a non-string rejects loudly.
- Tests: `test/test_sla.ml` unit-17 section (28 cases:
  `|=`/`&=` over variables and index places with
  float/bool negatives, two/three-target chains with
  evaluate-once and index targets plus non-place and
  compound-in-chain negatives, string-array
  read/write/copy/OOB cases, const-array cross-function/
  copy/repeat/string cases with assign-to-const and
  length-mismatch negatives, string relational
  literal/variable/empty-prefix cases with `==` and
  mixed-operand negatives); referee differential
  (`sla-differential-unit17.py`, 1115 checks): the five
  singleton demos are stdout-asserted in Arm A
  (`122_strcmp_lit` `-1,1,0,-1,1`, `136_top_const_arr`
  `63,20,3`, `193_str_array` `1,2`, `31_compound` `1`,
  `56_chain_ops` `5,5`), six new negative probes join
  Arm D and the `neg_string_array`/`neg_const_array`
  probes retire; full-corpus scan 925/925 pass
  (unit 16: 920, +5 exactly the singletons),
  0 test-failures, 0 regressions — the referee basic
  corpus is fully covered.
- Still loudly rejected (no basic-corpus demo needs
  these): first-class closure values (passing,
  returning, storing, formatting, reassigning, block
  bodies, aggregate/array/Vec/map closure results);
  scalar borrow parameters, `&` parameters, `&self`/
  `^self`, extern borrow parameters, borrow expressions
  outside call-argument position (borrow-conflict
  checking is not modelled); generic enums, generic
  impls/methods, generic extern functions; `Option`
  methods beyond `is_some`/`is_none`/`unwrap`/
  `unwrap_or`/`unwrap_or_else`/`map`/`and_then`
  (`expect`, plain-`Option` `copied`/
  `unwrap_or_default`) and `Result` methods beyond
  `is_ok`/`is_err`/`unwrap`/`unwrap_or`; `Vec<string>`,
  `Vec<f64>`, `Vec` of arrays/maps, `Vec::with_capacity`,
  `clear()` and other unlisted methods, bare `pop()`
  Option values, enum-element `Vec` equality; map/set
  `remove`, `keys`/`values`, iteration, indexing,
  equality, formatting, B-tree `i32` keys, non-`i32`
  map values, map/set parameters, returns, fields and
  payloads, bare `get`/`copied` values; string `==`/
  `!=` (use `str_eq`), string indexing, computed
  string switch scrutinees, string `match`
  scrutinees/patterns, string assignment inside
  loops, extern string parameters/returns,
  string-returning `main`; nested arrays, arrays of
  structs/enums, `Vec` struct fields, recursive
  aggregates, tuple/opaque structs, unions, trait
  impls, enum/struct arithmetic and enum equality,
  slices, `for` over collections, `while let`,
  do-while, `..=` ranges, switch as a value; `f32`,
  float remainder/bit operations/shifts, mixed
  int/float operations and comparisons, float struct/
  enum fields, float switch/match scrutinees, float
  methods; suffixed literal overflow, past-`i64`
  magnitudes, narrower-expectation overflow; struct/
  enum/`Vec` const values, forward const references,
  assignment to consts; optional chaining (`?.`,
  `??`, `??=`); format specifiers beyond `{}`.

## Unit 18 — differential expansion (muse 62514)

Unit 18 is a referee-differential expansion, not a
corpus widening: the basic corpus stays 925/925.
It closes the first Arm F gap batch over the referee
`tests/` corpus (1118 files).

- Unsigned zero comparisons (R3a): an unsigned value
  compared against literal zero with `< <= > >=`
  (either operand order) rejects loudly — the result
  is always true or always false. `== 0` / `!= 0` and
  nonzero bounds stay legal.
- Redeclaration (R3b): a second `let` of the same
  name in one block, a duplicate parameter name, and
  a top-level const sharing a function's name reject
  loudly. Shadowing in a nested block and sibling
  scopes stay legal.
- Generic overload conflicts (R3c): a generic
  template does not participate in overloading; one
  name may not denote both a generic function and a
  concrete function (`error.GenericOverloadConflict`),
  whether or not the template is ever instantiated.
  Generic-only and plain-only programs stay legal.
- String move tracking (R3d): a `String` is owned;
  a plain `let` binding of a String variable, a
  by-value String argument, and `return` of a String
  variable each move it. A later use rejects with
  `error.UseAfterMove`, naming the variable, the
  first consuming site, and the explicit-copy repair
  (`format("{}", v)`). Borrow reads (`len`, `str_eq`,
  printing, concatenation, comparison, format display
  arguments) do not consume; literal const operands
  and borrow parameters never enter the moved set,
  and `Vec`/`GrowVec` keep copy semantics. Moves
  merge across `if` branches by intersection over
  the non-diverging arms, so a move inside one
  returning arm does not poison the other arm.
- Arm F ledger: the fixed-tree run (1118 files) is
  pinned in `test/unit18-armf-ledger/` — F1
  referee-rejects 196/196 reject-ok, F2 must-pass
  103 with 656 outside-subset rejects pinned by
  first-diagnostic category, F3 must-pass 27 with
  102 outside-subset rejects, 33 multi-file cases
  deferred (single-file runner unsound). The
  `hollow_body_sentinel` case is pinned as
  sentinel-fails-as-designed (rc=1 proves the body
  survived compilation), never a differential
  failure. `test_unit_unsigned_binary_ops` is pinned
  reject: its `0u64 > max` constant form is rejected
  by the referee checker itself (D5 +
  `literalZero`), a referee self-contradiction; the
  frontend rejects with the same caliber.
- Tests: `test/test_sla.ml` unit-18 section (16
  cases: unsigned-zero rejects in both orders plus
  the legal `== 0` form, same-scope/parameter/
  const-function redeclaration rejects plus legal
  nested shadowing, generic-overload conflict plus
  generic-only legal, String let-move and
  by-value-argument `UseAfterMove` rejects,
  borrow-read and explicit-copy legals, and the
  branch-merge pair — one-arm move legal, both-arms
  move then use rejected); Arm F fixed-tree rerun
  196/103/656/27/102 as above; full-corpus scan
  925/925 pass, 0 test-failures, 0 regressions.
  Two pre-unit-18 tests whose programs the referee
  rejects (same-scope re-let; use after a String
  let-move) were rewritten to the referee-legal
  forms (nested-block shadowing; explicit copy).

## Unit 19 — Vec fields and field-place moves (muse 62756)

Slice A of the unit-19 expansion. A `Vec<T>` may now be a
struct or enum field (layout 24/8 with element validation;
`Vec<string>` stays rejected — string elements need the
ptr+len pair surface). Aggregate copy is deep for Vec
fields: struct Vec fields copy via `vec_copy_into`, nested
aggregates recurse, and enum payloads dispatch on the tag,
so clones are independent of the source (recursive
self-struct clones included). The Vec method surface grows
to `push`, `len`, `clone`, `remove` and `pop().unwrap()`;
`remove` returns the element and panics 86 out of bounds.
Iterator methods stay loudly rejected.

- Field-place move tracking: a by-value read of an owned
  field place moves that field. A later use of the same
  place or an ancestor containing it rejects with
  `error.UseAfterMove`, naming the field and the first
  consuming site; disjoint sibling fields stay usable
  (partial moves). Moves merge across `if` branches by
  reaching-path union over non-diverging arms, and
  consumption of a place inside a loop body rejects with
  `error.LoopConditionalConsume`. A by-value field move
  out of a temporary rejects with the bind-first repair.
  Extraction into a named binding keeps the parent live
  for its remaining fields.
- Arm F ledger: the fix4 run (1118 files) is pinned in
  `test/unit19-armf-ledger/` — F1 referee-rejects 196/196
  reject-ok (the candidate run's 3 TRUEFAIL-rc0 cases are
  cleared by the move tracking above), F2 must-pass 130
  with 629 outside-subset rejects, F3 must-pass 28 with
  101 outside-subset rejects, 33 multi-file cases deferred.
  Against the unit-18 ledger, 28 verdicts flip
  reject-to-pass; the 39 formerly Vec-field-blocked files
  reconcile item by item in the ledger notes (25 pass,
  4 advance to import / `Vec::new` inference blockers,
  8 F1 reject-ok retained with precise move diagnostics,
  2 advance to the `Vec<string>` layer). The
  `hollow_body_sentinel` pin is unchanged.
- Tests: `test/test_sla.ml` unit-19 cases (Vec fields in
  structs and enum payloads, deep-copy independence,
  `len`/`clone`/`remove` including panic-86 bounds,
  field-move use-after, unmodelled-place and
  loop-consume rejects, extraction-keeps-parent-live and
  recursive-clone legals); suite 691 passed / 0 failed /
  0 skipped; `test_sci` 558/0/0 unchanged; Arm F
  196/130/629/28/101 as above; full-corpus scan 925/925
  pass, 0 test-failures, 0 regressions.

## Unit 20 — ptr import resolution and the Raw_ptr surface (muse 63008)

Slice B of the unit-20 expansion: import resolution first.
`sa_std/ptr.sa` now resolves, and the ptr surface it
exposes is implemented end to end. The parser splits the
`ptr` type from `String` into a distinct `Raw_ptr` type;
the builtins `STR_PTR`, `STR_LEN`, `PTR_BYTE_ADD`,
`PTR_READ_U8`, `PTR_BYTE_AT` and `VEC_AS_PTR` lower
directly, `len(rawptr)` scans for the C-string
terminator, `int` casts to `ptr`, and raw pointers
compare with `Eq`. A `Raw_ptr` element materializes into
a `[ptr; N]` array through the C-string pair, so fixed
arrays of ptr accept both literal and inferred raw
elements.

- Deep-binding move tracking: filling a struct or enum
  literal from an owned struct/enum binding moves that
  binding, so a later read of the moved binding (or a
  navigation through it) rejects with
  `error.UseAfterMove`. This clears the candidate run's
  single F1 TRUEFAIL-rc0
  (`test_error_deep_copy_literal_live_binding`), which
  the unit-19 baseline had masked behind the unresolved
  `sa_std/ptr.sa` import.
- Arm F ledger: the fix5 run (1118 files) is pinned in
  `test/unit20-armf-ledger/` — F1 referee-rejects 196/196
  reject-ok, F2 must-pass 148 with 611 outside-subset
  rejects, F3 must-pass 28 with 101 outside-subset
  rejects, 33 multi-file cases deferred. Against the
  unit-19 ledger, 18 verdicts flip reject-to-pass with
  zero regressions: 9 of the 10 ptr.sa-only scope files
  clear (`push_preserved_element` stays at the
  `Vec<string>` layer) plus 9 ptr-adjacent files. The
  unresolved-import category drops from 62 to 52. The
  `hollow_body_sentinel` pin is unchanged.
- Tests: `test/test_sla.ml` unit-20 cases (ptr builtins,
  `len(rawptr)`, int-to-ptr cast, raw-ptr `Eq`, ptr
  fixed arrays, literal deep-binding move rejects);
  suite 694 passed / 0 failed / 0 skipped; `test_sci`
  558/0/0 unchanged; Arm F 196/148/611/28/101 as above;
  full-corpus scan 925/925 pass, 0 test-failures,
  0 regressions.

Slice C of the unit-20 expansion: `Vec<string>` string
elements. String elements use a 16-byte ptr+len pair slot:
push materializes the pair (a frame-local buffer is copied
to the heap so stored elements are durable, like string
array element stores), index reads load the pair into
durable result slots, element copies move both words, and
the full Vec method surface (`push`, `len`, `clone`,
`remove`, `pop().unwrap()`, `Eq`) works over string
elements, including `Vec<string>` struct fields. The
unit-8 `Vec<string>` loud reject is retired.

- Push move accounting: a vec push moves a non-copy-like
  element into the container, so pushing an owned String
  binding records it moved (naming the vec push); a
  second push of the same binding rejects with
  `error.UseAfterMove`. Literal const operands are shared
  and never move, and borrow parameters are not
  transfers. This clears the candidate run's single F1
  TRUEFAIL-rc0 (`test_error_push_element_reuse`).
- Arm F ledger: the slicec6 run (1118 files) is pinned in
  `test/unit20-armf-ledger/` — F1 referee-rejects 196/196
  reject-ok, F2 must-pass 149 with 610 outside-subset
  rejects, F3 must-pass 29 with 100 outside-subset
  rejects, 33 multi-file cases deferred. Against the
  slice-B ledger, 2 verdicts flip reject-to-pass with
  zero regressions (`test_unit_push_preserved_element`,
  the last ptr.sa-only scope file, and
  `test_vec_eq_regression/07_string_elements`); 2 F3
  rejects advance past the `Vec<string>` layer to the
  undefined-function blocker. The `hollow_body_sentinel`
  pin is unchanged.
- Tests: `test/test_sla.ml` unit-20 slice-C cases (string
  element push/index/pop/remove/`Eq`, index write with
  copy isolation, struct-field `Vec<string>`, owned
  push-once legal and push-reuse `UseAfterMove` reject);
  suite 698 passed / 0 failed / 0 skipped; `test_sci`
  557/1/0 with the single failure
  (`tls server asm 1302 mtls openssl`) reproduced with
  the identical signature on the clean c038d45 baseline
  arm in the same window (556/2, the extra baseline
  failure being the baseline build's missing `main.exe`
  for `tui pty interp`) — a baseline flake, not a slice-C
  regression, landed under muse 63297's baseline-signature
  ruling; Arm F 196/149/610/29/100 as above; full-corpus
  scan 925/925 pass, 0 test-failures, 0 regressions.


Slice D of the unit-20 expansion: `Vec` iterator chains.
`v.iter()` yields a lazy iterator value over the Vec's
elements; adapters `rev()`, `skip(n)` and `take(n)` compose
in any order (let-bound chains included), and the terminals
`count()`, `find(|x| ...)`, `max()`, `fold(init, |acc, x|
...)` and `map(|x| ...)` (materializing a new `Vec`) close
the chain. Iteration reads elements without consuming the
Vec, matching the referee's by-value element copies.

- Typing: `count` returns `i32`; `find` and `max` return
  `Option<elem>` (`None` on empty / no match); `max`
  compares in the element's own integer ordering (unsigned
  elements order unsigned, string elements reject loudly);
  `fold`'s accumulator type comes from the init value,
  widened through the closure body (string accumulators
  supported); `map` materializes `Vec<closure result>`.
  Closure arity is checked loudly: `fold` takes exactly
  two parameters, `map`/`find` exactly one, and unknown
  iterator methods reject by name.
- Arm F ledger: the sliced run (1118 files) is pinned in
  `test/unit20-armf-ledger/` — F1 referee-rejects 196/196
  reject-ok, F2 must-pass 156 with 603 outside-subset
  rejects, F3 must-pass 30 with 99 outside-subset
  rejects, 33 multi-file cases deferred. Against the
  slice-C ledger, 8 verdicts flip reject-to-pass with
  zero regressions (the 7 F2 iter cases plus
  `text_ownership/rail`); the Vec-no-method category for
  iter chains drops 8 to 0. The `hollow_body_sentinel`
  pin is unchanged.
- Tests: `test/test_sla.ml` unit-20 slice-D cases (count /
  rev / skip / take chains, find hit and miss, max over
  empty / single / negatives / u64, fold product and
  string accumulator with captures, map materialization,
  let-bound chains, and loud rejects for fold/map closure
  arity, string-element max and unknown methods); suite
  713 passed / 0 failed / 0 skipped; `test_sci` 558/0/0
  on the single rerun (the five-gate run's lone failure,
  `asm e2e pty`, passed on rerun in the same window — a
  pty flake, not a slice-D regression); Arm F
  196/156/603/30/99 as above; full-corpus scan 925/925
  pass, 0 test-failures, 0 regressions.

Unit 21 (import52, muse 63543), slices S1+S1b: real import
expansion and aggregate fixed arrays. `@import "path"` now
resolves through a real loader (`lib/sla/sla_import.ml`):
relative paths, `sla_std/` and `import_fixtures/` roots,
transitive merging with deduplication, and loud
`FileNotFound` rejection when a path resolves nowhere (the
F1 `neg_file_not_found_*` referee rejects stay rejected, now
by the loader itself). Fixed arrays generalize from
primitive elements to any declared element type: struct/enum
element arrays lay out by element stride and alignment,
literals and repeats deep-copy per slot, out-of-bounds index
reads yield the zero aggregate, index/field writes panic
(87), method receivers alias the element slot, and
`deep_fixup`/mono track aggregate elements.

- Arm F ledger: the S1+S1b run (1118 files) is pinned in
  `test/unit21-armf-ledger/` — F1 referee-rejects 196/196
  reject-ok, F2 must-pass 163 with 596 outside-subset
  rejects, F3 must-pass 30 with 99 outside-subset rejects,
  33 multi-file cases deferred. Against the unit-20
  slice-D ledger, 7 verdicts flip reject-to-pass with zero
  regressions (5 import-loader cases:
  `test_unit_import_single_import_chain`,
  `test_unit_import_transitive_type_surface`,
  `test_unit_sla_import`,
  `test_unit_sla_import_nested_contract`,
  `test_unit_sla_import_sa_std_output_path`; 2 aggregate
  fixed-array cases: `test_unit_array_struct_field_cleanup`,
  `test_unit_def_batch1_r4_array_elem_transfer`). The
  `hollow_body_sentinel` pin is unchanged. Remaining
  import52 work after S1c1 (below): S1c2 extern/variadic
  overloads and S1c3 `@overload` operator sets, S2
  `sla_std/wrap` smoke, S3 pkgjson/imported macros, S4
  `sa_std` surfaces by family.
- Tests: `test/test_sla.ml` unit-21 cases (aggregate array
  literals/repeats, out-of-bounds zero, index assignment,
  owned deep-copy isolation, whole-array assignment, import
  chain probes); suite 721 passed / 0 failed / 0 skipped;
  `test_sci` 558/0/0; Arm F 196/163/596/30/99 as above;
  full-corpus scan 925/925 pass, 0 test-failures,
  0 regressions.

Unit 21 slice S1c1: plain overload sets. Same-name plain
functions now form an overload set in mono
(`lib/sla/sla_mono.ml` only; lowering is unchanged):
members are grouped and mangled to member symbols
(`name__ov_<tag>`, e.g. `pick__ov_f64`), and each call is
resolved exact-after-inference against the argument types
— by type, by arity, and for literals only when exactly
one candidate fits. Imported sets resolve the same way,
and a member symbol stays directly callable as the escape
hatch. The referee rejects stay loud and specific:
an ambiguous literal is `AmbiguousCall`, a call no member
matches names the candidates, members differing by return
type only are `Redeclaration`, a generic template mixed
into a concrete set is `GenericOverloadConflict` (a lone
generic still stands alone), a bare set name is
`AmbiguousCall`, and a user function spelled with the
reserved `__ov_` marker is rejected. Probes: 12/12
(6 accepts: by-type, by-arity, literal-unique,
member-symbol, imported, diag-trio; 6 rejects as above,
all RC 2). Tests: 11 `test/test_sla.ml` S1c1 cases
(5 `expect_run`, 6 `expect_sla_error`).
Candidate gates (htch-runtime, OCaml 4.14.1/dune 3.14.0,
tree 503c091+S1c1): build RC 0; rebuilt suite 732
passed / 0 failed / 0 skipped (721 at S1b + the 11 S1c1
cases); `test_sci` 558/0/0; Arm F 1118 files — F1
196/196 reject-ok, F2 pass 163→169 / reject 596→590,
F3 pass 30 / reject 99, DEFERRED 33; ledger-diff against
S1b is 11 changes with 0 regressions: the 6 overload
accepts flip reject→pass, and 5 rejects keep their
verdict with sharper diagnostics (AmbiguousCall and
no-match naming the candidates, return-only and identical
redeclarations as `Redeclaration` with the reason, and
`test_unit_closing_e_once_fn_symbol` moving from
undefined-variable to the unresolved import behind the
now-resolving symbol); full-corpus scan 925/925 pass,
0 test-failures.

Unit 21 slice S1c2: extern, variadic and operator
overloads, plus FB-025. `extern "C"` blocks and
`extern "C" fn` declarations parse, and prototypes group
with definitions per signature into the S1c1 overload
sets, the variadic marker riding in the member key so an
identical-fixed fixed/variadic pair stays two distinct
members. Variadic `...` parameters lower with
`va_next_i32`; arity matching floors at the fixed count,
and a too-few call is the specific no-overload diagnostic
naming the candidates (`test_error_overload_variadic_too_few`
stays a loud F1 reject). `@overload Type { fn +(self,
other) }` parses and binary operators dispatch statically
to the declared member. FB-025: constant folding is
checked i64 arithmetic — `div`/`rem` overflow at
`MIN / -1` abandons folding and takes the runtime path
instead of trapping at compile time. Tests: 10
`test/test_sla.ml` S1c2 cases (7 `expect_run`: extern
by-type, variadic pair, variadic singleton legacy,
variadic floor by type, variadic mixed trailing,
overload add operator, const-fold div/rem overflow
abandons; 3 `expect_sla_error`: variadic too-few, bare
overload, duplicate extern proto).
Candidate gates (htch-runtime, OCaml 4.14.1/dune 3.14.0,
tree ca1c985+S1c2): build RC 0; rebuilt suite 742
passed / 0 failed / 0 skipped (732 at S1c1 + the 10 S1c2
cases); `test_sci` 558/0/0; Arm F 1118 files — F1
196/196 reject-ok, F2 pass 169→175 / reject 590→584,
F3 pass 30 / reject 99, DEFERRED 33; ledger-diff v3
against S1c1 is 6 verdict flips reject→pass (the 4 S1c2
referee targets, `test_unit_variadic_define`, and the
FB-025 `test_unit_const_fold_div_rem_overflow`, which
the pre-fix S1c2 run had as TRIAGE) with 0 cand-only
failures — the only TRIAGE in both runs is the
hollow-body sentinel — and 17 diagnostic-only changes
(verdicts unchanged, pins updated); full-corpus scan
925/925 pass with an identical passing set, 0
test-failures.

Unit 21 slice S2: import52 slice 2 — sla_std wrap
surfaces, borrow/slice/fallible, Box.

Base: `14ff5e1` (S1c2, muse-booked). Scope (muse 63908): the 11
`sla_std/wrap` smoke files plus `extern_probe_mem_free`; the F1 negative
`neg_fallible_result_discarded_wrap` must stay rejected.

S2a1 — i1 and modelled .sai extern surfaces:

- `i1` primitive type in the parser.
- Modelled `.sai` extern surface table for math / num / modstate /
  ts_host / print in `sla_import`, with seeded-span independence;
  `resolved_imports` covers the four import paths and print-extern
  deduplication in `sla_lower`.
- Probes: the 5 wrap targets (math, num, modstate, ts_host, print)
  pass; `test_sla` 742/0 at this step (reported sent63950).

S2a2 — borrow, slice, fallible, Box:

- Borrow/slice surface: `Slice_ty` / `Ref_ty` / `Ref` in the AST,
  parsing for `&place`, `&name`, `name:&T`, `&[u8][owner]`, pref
  parameters, `__slice_view` and slice indexing in mono/lower, pref
  slot write-back.
- Fallible surface: `T!` return materialization and bare-drop
  rejection, covering the assert / io / env / fmt / regex / thread
  wrap surfaces. The discarded-fallible negative stays rejected.
- Box modelling (mirror of the Vec native modelling, semantics from
  sci `sa_std/core/memory/raw.sa`, `Box_value=+0`): `Box_ty`,
  `Box::new` (alloc 8, store value at +0), `Box::into_raw` (base as
  u64, castable `(raw as ptr)`), `PTR_NULL`, `PTR_READ_U64`,
  `sa_std/core/box.sa` in `resolved_imports`. `extern_probe_mem_free`
  passes, including the second roundtrip after `sla_mem_free(^p)`.
- Scalar `^` marking fix (sent64175), verified by the full
  `test_sla` rerun 743/0/0.

Arm F cand-only fixes (2, both fixed before the gates)

1. `neg_fallible_sugar_param`: `T!` sugar in parameter position was
   accepted; the parser now rejects it loudly.
2. `test_error_view_args_copy_read_move_hazard`: borrowing a root and
   by-value moving a Vec field of the same root in one call was
   accepted; `lower_user_call` now raises `error.BorrowConflict` for
   a same-root owned-field place moved by value (Copy reads exempt).

Gates (htch-runtime, OCaml 4.14.1 / dune 3.14.0, tree 14ff5e1+dirty6, 2401+/65-)

| gate | result |
|---|---|
| build | RC 0 |
| test_sla | 743 passed / 0 failed / 0 skipped, RC 0 |
| test_sci | 558 passed / 0 failed / 0 skipped, RC 0 (baseline-identical) |
| scan | 925/925, TESTFAIL 0, RC 0 |
| Arm F | 1118 files RC 0; F1 reject-ok 196, TRIAGE 1 |

Arm F versus the S1c2r baseline, recomputed per relative path (the
driver's own ledger-diff keyed on file/name/path and was unusable):
pass 205 -> 245 (+40 reject->pass), reject 683 -> 643, reject-ok
196 -> 196, TRIAGE 1 -> 1 (`hollow_body_sentinel`, no main,
pre-existing), deferred 33 -> 33. Regressions pass->nonpass: 0;
reject-ok lost: 0; 266 files keep verdict/rc with the diagnostic
advanced to the next blocker.

The 40 new passes: the 11 wrap smokes (assert, env, fmt, io, math,
modstate, num, print, regex, thread, ts_host), `extern_probe_mem_free`,
and 28 files previously blocked on "borrow types (&T) is not in the
sla unit 7 subset" (borrow_vec_field_call_arg, view_args_copy_read x4,
vec_index_assign family, text_vecindex temp-retire family, field-move
cleanup family, and peers; full list in
`unit21-s2a2-verdict.txt`).

Residual limits (carried, not hidden):

- `from_raw` / `unsafe` / `!restored` are not modelled yet.
- Box drop is leak-style, following the Vec precedent.
- Adding `box.sa` to `resolved_imports` changes the
  unresolved-import diagnostic text; classified in the ledger diff.

Evidence: `ocaml-sci-sla-59527-logs/unit21-s2a2-{verdict.txt,ledger-diff.txt,gates-*.log,gates-armf.jsonl}`,
final gates report sent64298.

Unit 21 slice S3: bear integration plus user macros (S3a).

Base: `3844676` — S2 (`18716be`) rebased cleanly 28/28 onto
bear `5ddf0245`; baseline gates on the rebased tree: build
RC 0, `test_sla` 743/0/0, `test_sci` 621/0/0 (bear's new
tests included), scan 925/925, Arm F F1 196 / F2 pass 212 /
F3 pass 33. Scope (muse 64778): S3a user macros; imported
`[MACRO]` address semantics and imported inline field args
stay S3b.

S3a — user macros, expanded at lowering time per call site:

- L1 parser/AST: `macro` declarations with a registry;
  duplicate macro names and duplicate parameter names raise
  Redeclaration; `inline macro` stays loudly rejected.
- L2 statement expansion: parameters assigned in the body or
  forwarded as places substitute the caller's place
  (identifier/field/index/deref), other parameters evaluate
  once into a fresh temp; macro-body locals are renamed
  fresh per expansion (hygiene); nested macro calls expand
  recursively; `break`/`continue` bind to loops inside the
  body. Inline expansion inherits block-exit retire of
  aggregate locals and early-return cleanup ordering.
- L3 typed parameters: a declared parameter type is visible
  in the body and checked at the call site (TypeMismatch
  naming macro, parameter and both types); untyped
  parameters keep inference.
- L4 leading-output expression form: when the first
  parameter satisfies the leading-output name rule and
  declares a type, a call in expression position may omit
  the output argument; expansion yields a fresh temp at the
  declared type. Name-rule failure is an arity error; an
  untyped leading output in expression position raises
  MacroExpressionOutputUntyped.
- L5 move/consume: `^value` move uses move the argument
  place exactly once (direct, forwarding, both-branch,
  call-arg, aggregate-field and deref forms); value
  arguments evaluate once; consuming a parameter in only
  one branch raises MacroConditionalConsume. Prefix deref
  (`*e`, `&*p`, `&**b` chains), borrow-let bindings and
  `if` without `else` as a value landed as enabling fixes
  on this path; two `test_sla` cases that pinned the old
  loud rejections now run.

Gates (htch-runtime, OCaml 4.14.1 / dune 3.14.0, tree
3844676+dirty6, 3115+/117-; fix2 run 02:27–02:35 CST)

| gate | result |
|---|---|
| build | RC 0 |
| test_sla | 743 passed / 0 failed / 0 skipped, RC 0 |
| test_sci | 621 passed / 0 failed / 0 skipped, RC 0 (baseline-identical) |
| scan | 925/925, TESTFAIL 0, RC 0 |
| Arm F | 1118 files RC 0; F1 reject-ok 196, F2 pass 227 / reject 532, F3 pass 33 / reject 96, TRIAGE 1, DEFERRED 33 |

Arm F versus the S3 baseline: 15 verdict flips, all
reject→pass, cand-only failures 0, reject-ok 196 stable,
TRIAGE 1 stable (`hollow_body_sentinel`, pre-existing). The
15 new passes: the 5 S3a macro targets
(`typed_macro_params`, `macro_expr_output`,
`text_user_macro_branch_cond_copy`,
`text_user_macro_agg_local_retire`, `user_macro_direct`)
plus 10 files unblocked by the enabling fixes
(`d8_transitive_readonly_ok`,
`borrowed_let_primitive_call_condition`, `deref_binop_operand`,
`filtered_primitive_call_direct`,
`first_type_id_stack_slot_param_direct`, `math`,
`refcell_payload_accounting`,
`standalone_borrow_pointer_field`, `text_extract_root_release`,
`view_types_stage1`). All 8 F1 macro negatives stay rc=2.

Residual limits (carried, not hidden):

- Imported-macro address semantics
  (`imported_macro_address_direct`) and imported inline
  field macro arguments (`def6b_inline_field_macro_arg`)
  are S3b, not S3a.
- RefCell payload accounting passes through the macro
  paths above; a modelled `refcell.sa` surface beyond that
  is not claimed.

Evidence: `ocaml-sci-sla-59527-logs/unit21-s3a-fix2-gates-{driver,build,test_sla,test_sci,scan,armf}.log`,
`unit21-s3a-fix2-gates-{ledger-diff.txt,armf-summary.txt}`,
probe layering `ocaml-sci-sla-59527-unit21-s3a-probe-layering-20261219.md`,
final gates report sent65196.

## Unit 21 S3b — imported modelled macros (this commit)

Imported `.sa` macro surfaces now resolve through modelled
seed declarations instead of rejecting at import. On the
S3a base (`3f9645f`), `lib/sla/sla_import.ml` seeds the
corpus-called SA macros (fs, json and wrap families) as SLA
`macro` declarations with their externs, and
`lib/sla/sla_lower.ml` carries the lowering support:

- Modelled-import seeding with a per-expansion distinct-span
  counter (base 1_000_000_000), so seeded expansions no
  longer collide with real declaration spans.
- Macro place classification by global fixpoint: an argument
  forwarded to a nested macro call is a place only when the
  nested parameter is a place; literal arguments to value
  parameters stay values.
- Raw-pointer place ownership: `RAW_ALLOC`-derived bindings
  release at scope exit and on the return edge (alias copies
  do not transfer ownership; overwrite frees the old block
  first), closing the referee `MemoryLeak` on
  macro-assigned raw-pointer places.
- `&out_handle` extern parameters lower through the pointer
  ref-argument path, including ptr pair-slots for macro
  calls.
- Pointer/string surface: `Raw_ptr` versus string-literal
  equality compares contents via `__sla_str_cmp`; u64
  handles convert to pointers and `^0` is the null literal
  on this surface.
- `JSON_KIND` presents a signed (i32) macro surface over
  the u32 `sa_json_kind` extern (same-width reinterpret);
  the unit-18 unsigned-zero guard for user code is
  unchanged.
- Unannotated unsuffixed integer-literal `let` slots widen
  when addressed by an `&i64` parameter (seed widened,
  truncate on write-back; annotated/suffixed slots still
  reject), and macro place parameters accept `Deref`
  (`*boxed`, `**nested`).

Gates (htch-runtime, OCaml 4.14.1 / dune 3.14.0, tree
`3f9645f`+dirty2 `sla_import.ml`/`sla_lower.ml`,
842+/46-; gates driver 05:14–05:22 CST 2026-12-19)

| gate | result |
|---|---|
| build | RC 0 |
| test_sla | 743 passed / 0 failed / 0 skipped, RC 0 |
| test_sci | 621 passed / 0 failed / 0 skipped, RC 0 |
| scan | 925/925, TESTFAIL 0, RC 0 |
| Arm F | 1118 files; pass 260→278, reject 628→609, reject-ok 196, deferred 33, TRIAGE 1→2 |

Arm F versus the S3a-fix2 ground: 19 changes — 18
reject→pass (the imported fs/json/macro/wrap targets plus
`fallible_status_discard`, `checked_add_macro_output`,
`def_sab_phistate_byte_macro_loop`, `pkgjson_codegen`,
`ptr_add_macro_output`, `repeated_ptr_byte_at`,
`text_ptr_param_alias_macro`) and one reject→TRIAGE,
`test_extern_final_io.sla`, which is a documented stdin
deviation, not a regression: the baseline masked it at
import reject, S3b resolves the import, and the Arm F
runner feeds no stdin; with `fin-line` fed it passes
(RC 0). Cand-only true failures 0. The 15-case S3b probe
went 6/15 → 15/15 across layers L1–L4.

Residual limits (carried, not hidden):

- `test_extern_final_io.sla` needs the batch runner's
  stdin feeding to pass end-to-end; the Arm F runner does
  not feed stdin.
- Modelled surfaces cover the macros the corpus calls;
  unmodelled `.sa` macros still reject loudly at import.

Evidence: `ocaml-sci-sla-59527-logs/unit21-s3b-{verdict.txt,gates-ledger-diff.txt,gates.done}`,
`unit21-s3b-gates-{build,test_sla,test_sci,armf,scan}.log`,
probe layering `ocaml-sci-sla-59527-unit21-s3b-*-layering-20261219.md`,
gates report sent65566.

## Unit 21 S4a — modelled `.sai` path aliases and string-const borrow materialisation (this commit)

On the S4 step-0 baseline (`cedcb2d`, muse 65653), the
S4a probes first re-layered the unresolved surface: a
synthetic `import string.sa` + `STR_LEN` probe already
passed on the baseline, so `string.sa` needs no modelled
entry; the 85-file first-diagnosis scan showed every
first cause is an unresolved import (`.sai` face 68,
`.sa` face 17; ptr/vec/slice/string.sa first-cause 0),
with the long string path
`sa_std/string/string/string.sai` among the largest
clusters. S4a lands two steps in `lib/sla/sla_import.ml`
and `lib/sla/sla_lower.ml`:

- Step 1, modelled-path aliases:
  `canonical_modelled_sai_path` maps the corpus long
  spellings onto the modelled shim keys
  (`sa_std/string/string/string.sai` →
  `sa_std/string.sai`, `sa_std/io/io.sai` →
  `sa_std/io.sai`, `sa_std/fmt/fmt.sai` →
  `sa_std/fmt.sai`), applied both at modelled lookup and
  in the spliced-key dedup, so a file importing both
  spellings (directly, or through the modelled
  `string.sa` sai-dep) splices the externs once.
- Step 2, string-const borrow materialisation: a
  `&SLA_STR_n` const operand (`STR_PTR` on a literal)
  now materialises through a borrow temp before the
  cast, in `ensure_reg` and in the Raw_ptr→integer cast
  path. The flattener parses `&<src>` as a borrow whose
  source must be a bare register/@const name, so
  `&SLA_STR_1 as u64` trapped ForbiddenSyntax ("borrow
  source must be a register"); borrow bare, then cast
  the register.

Gates (htch-runtime, OCaml 4.14.1 / dune 3.14.0, tree
`cedcb2d`+dirty2 `sla_import.ml`/`sla_lower.ml`,
51+/5-; gates driver to 06:33 CST 2026-12-19, baseline
unit21-s4base on clean `cedcb2d`)

| gate | result |
|---|---|
| build | RC 0 |
| test_sla | 743 passed / 0 failed / 0 skipped, RC 0 |
| test_sci | 643 passed / 1 failed / 0 skipped, RC 1 — sole FAIL `fmt bytes_into five-arg interp (runtime: store to non-pointer)`, identical signature and count in the s4base baseline, cand-only failures 0 |
| scan | 925 P, TESTFAIL 0, RC 0; scan-passing identical to s4base |
| Arm F | cand 1119 files pass 283 (F1 reject-ok 196, F2 pass 248 / reject 511, F3 pass 35 / reject 94, TRIAGE 2, DEFERRED 33) vs base 1118 pass 278 |

Arm F versus the s4base ground: 4 corpus files
reject→pass (`test_unit_d13_d14_str_surface`,
`test_unit_def_sla_strview_format_len`,
`test_unit_def_zig_str_trio_bundle`,
`test_unit_def_zig_str_trio_parser`), plus the
`tmp-s4a-trap/min.sla` probe file in the candidate set;
regressions 0, TRIAGE the same 2 no-main cases. Verdict
PASS on differential caliber; the `test_sci` red is
baseline-identical and is reported as such, not claimed
green.

Residual limits (carried, not hidden):

- The `.sai` face (68 of the 85 unresolved first
  causes) remains the main S4 frontier; S4a covers the
  string long-path alias cluster and the string-const
  trap it exposed, not the whole `.sai` surface.
- The `fmt bytes_into` `test_sci` failure pre-exists on
  the `cedcb2d` baseline and is not an S4a regression;
  it stays open for its owning line.

Evidence: `ocaml-sci-sla-59527-logs/unit21-s4a2-{verdict.txt,gates.done,gates-ledger-diff.txt}`,
`unit21-s4a2-gates-{build,test_sla,test_sci,scan,armf,driver}.log`,
baseline `unit21-s4base-gates-*`, probe layering
`ocaml-sci-sla-59527-unit21-s4a-{layering,string-probe-layering,unres-scan-layering}-20261219.md`,
verdict report sent65724, landing release muse 65729.

## Unit 21 S4b-1 — modelled process/time/fs/term surfaces and `&place` raw-ptr arguments (this commit)

On the S4a head (`c9ad04c`, bear `8e046f62`), S4b-1
widens the modelled `.sai`/`.sa` surface and the
argument lowering the SA extern face needs, in
`lib/sla/sla_import.ml` and `lib/sla/sla_lower.ml`
(408+/13-):

- Modelled surfaces G1–G4: process, time, fs and term
  `.sai` signature sets mirroring the referee
  declarations, plus the process `.sa` macro surface
  (G1b); the fs macro bodies depend on the modelled
  `fs.sai` externs they call.
- `&place` as a raw `ptr` argument (G4):
  `place_addr_as_ptr` materialises the address of a
  `&place` argument for plain `ptr` parameters (the SA
  surface takes `&argv[0]`-form arguments), reusing the
  `ref_place_addr` materialisation without its
  pointee-type equality demand — aggregate homes and
  resolved places are already addresses, scalar and
  raw-ptr bindings take a seeded slot with write-back,
  a string binding contributes its byte pointer.
  `lower_arg` routes `Ref` arguments to it only for
  `Raw_ptr` parameters; other plain parameters still
  reject `&` arguments loudly.
- String-const borrow in pointer operands (G3): a
  `&SLA_STR_n` register operand in `ptr_add`/load
  position materialises into a temp first, the same
  ForbiddenSyntax trap S4a fixed on the cast path.
- Macro-expansion drain (G4): `lower_macro_call` now
  drains pending write-backs and index miss labels
  after lowering an expansion, mirroring
  `lower_user_call`, so a `&place` macro argument's
  bounds-check label cannot dangle.
- Tail divergence check (G3): the value-tail promotion
  check folds preceding `let` bindings into the
  environment before asking whether the tail diverges,
  so a let-bound fallible scrutinee matched with
  returning arms is no longer misread as a void tail.

Gates (htch-runtime, OCaml 4.14.1 / dune 3.14.0, tree
`c9ad04c`+dirty2 `sla_import.ml`/`sla_lower.ml`,
408+/13-; gates driver 09:26:30 CST 2026-12-19,
baseline unit21-s4bbase4 on clean `c9ad04c`, bear
`8e046f62`)

| gate | result |
|---|---|
| build | RC 0 |
| test_sla | 743 passed / 0 failed / 0 skipped, RC 0 |
| test_sci | 645 passed / 2 failed / 0 skipped, RC 1 — FAIL set byte-identical to base4 (`tls server asm 1302 mtls openssl`, `fmt bytes_into five-arg interp`), cand-only failures 0 |
| scan | 925 P, TESTFAIL 0, RC 0; scan-passing identical to base4 |
| Arm F | cand 1119 files: F1 TRUEFAIL-rc0 8 / reject-ok 188, F2 pass 257 / reject 501 / TRIAGE 1, F3 pass 39 / reject 90 / TRIAGE 2, DEFERRED 33; base4: F1 reject-ok 196, F2 pass 248 / reject 511, F3 pass 35 / reject 94 / TRIAGE 2, DEFERRED 33 |

Arm F versus the base4 ground: 22 changes. 13 are
reject→pass gains (`term_main`,
`test_extern_final_abort_main`,
`test_extern_final_term`, `test_smoke1_json`,
`test_unit_def_sab_fmt_bool_i1`,
`test_unit_fs_write_ptr_temp_capability`,
`test_unit_process_argv_set_via_ref`,
`test_unit_std_import`,
`test_unit_while_byte_match_direct`,
`test_unit_wrap_fs_smoke`,
`test_unit_wrap_process_smoke`,
`test_unit_wrap_term_smoke`,
`test_unit_wrap_time_smoke`).

The other 9 changes are recorded as exposed gaps, not
hidden and not candidate regressions (muse ruling
66186, route A: land S4b-1 with the ledger as-is):

- 8 `neg_borrow_*` files move reject-ok→TRUEFAIL-rc0
  (`annotation_bad`, `escape_return`, `escape_store`,
  `merge_origins`, `move_owner`, `newtype_copy`,
  `unknown_call`, `use_after_free`). On base4 these
  rejected at the unresolved `sa_std/fs.sai` import
  wall, not at any borrow check; the candidate
  resolves the import, and sla has no borrow-origin
  diagnostics yet (`BorrowAnnotationInvalid` /
  `BorrowEscape` / `BorrowUseAfterInvalidation` over
  the `&[u8][origin]` annotation system), so the
  negative cases compile. Removing the import wall
  exposed a pre-existing missing check; it did not
  remove a check that existed. These 8 are TRUEFAIL
  in the ledger until the borrow-origin slice lands.
- 1 `test_unit_def_dropplan_vec_scalar_struct` moves
  reject→TRIAGE (rc 1, measured panic 8811, RSS growth
  over bound): a `Vec` of scalar-field structs leaks
  element boxes through shallow release, a
  pre-existing dropplan classification gap previously
  masked by the Result-pattern wall.

Residual limits (carried, not hidden):

- Borrow-origin diagnostics are the next slice
  (S4b-2, muse 66186 priority): annotation-invalid,
  escape, and use-after-invalidation checks over the
  existing S2/S3a borrow machinery; the 8 TRUEFAIL
  above are its acceptance set.
- Dropplan deep release for aggregate elements
  follows borrow-origin; the dropplan TRIAGE stays
  open until then.
- The two `test_sci` reds pre-exist on base4 and are
  not S4b-1 regressions; they stay open for their
  owning lines.

Evidence: `ocaml-sci-sla-59527-logs/unit21-s4bcand1-gates-{driver,build,test_sla,test_sci,armf,scan}.log`,
`unit21-s4bcand1-gates-ledger-diff.txt` (22-change
table), `unit21-s4bcand1-gates-armf-summary.txt`,
baseline `unit21-s4bbase4-gates-*`, borrow-origin
recon `unit21-s4b1-borrow-origin-recon-20261219.md`,
gates verdict sent66175, landing ruling muse 66186,
ack sent66190.

## Unit 21 S4b-2 \u2014 borrow-origin diagnostics (this commit)

On the S4b-1 head (`05d4275`, bear `8e046f62`), S4b-2
lands the borrow-origin slice muse 66186 prioritised:
the four referee diagnostics over the `&[u8][origin]`
annotation system, in `lib/sla/sla_ast.ml`,
`lib/sla/sla_parser.ml` and `lib/sla/sla_lower.ml`
(344+/6-):

- Origin capture (parser/AST): `parse_ty` records the
  `[owner]` of a `&[T][owner]` slice type into parser
  state; function, method and `@overload` parsing
  reset it before the return type and store it as
  `func_decl.ret_borrow_origin`, so a borrow-return
  annotation survives into lowering.
- View tracking (lowering): `view_origins` maps each
  live view binding to its origin root (innermost
  first), `view_invalidated` holds origins killed in
  the current body (monotone), and `cur_ret_origin`
  carries the current function's borrow-return
  annotation. A view-producing expression resolves
  through a view binding, an origin-annotated call
  (the root of its origin argument), or a
  `__slice_view` production.
- `BorrowAnnotationInvalid`: a borrow return
  annotated `[owner]` where `owner` is not one of the
  function's parameters rejects at declaration.
- `BorrowEscape`: returning a borrow view from a
  function with no origin annotation, or under an
  annotation naming a different origin, and storing
  a borrow view into a struct field, reject; v1
  borrows are non-escaping and may only be returned
  under an origin-annotated signature naming the
  same root.
- `BorrowUseAfterInvalidation`: reading a view whose
  origin was moved, freed, or passed to a call that
  may invalidate it rejects; invalidation is
  origin-level, and an origin with no live view
  records nothing.
- `BorrowOriginMerge`: rebinding a view to a view of
  a different origin rejects; views of different
  origins do not merge in one binding.
- The `&`-parameter argument check and the unit 19
  use-after-move check cover the remaining acceptance
  cases (`neg_borrow_origin_not_binding` was already
  reject-ok; `neg_borrow_newtype_copy` now rejects
  on its moved field once the import wall is gone).

Gates (htch-runtime, OCaml 4.14.1 / dune 3.14.0, tree
`05d4275`+dirty3, 344+/6-; gates driver 09:55:54 CST
2026-12-19, done 10:03:30 CST, baseline = S4b-1
candidate ledger `unit21-s4bcand1`, bear `8e046f62`)

| gate | result |
|---|---|
| build | RC 0 |
| test_sla | 743 passed / 0 failed / 0 skipped, RC 0 |
| test_sci | 645 passed / 2 failed / 0 skipped, RC 1 \u2014 FAIL set identical to base4 (`tls server asm 1302 mtls openssl`, `fmt bytes_into five-arg interp`), cand-only failures 0 |
| scan | TESTFAIL 0, RC 0; scan-passing identical |
| Arm F | 1119 files, ARMF_RC 0: F1 reject-ok 196, F2 pass 257 / reject 501 / TRIAGE 1, F3 pass 39 / reject 90 / TRIAGE 2, DEFERRED 33 |

Arm F versus the S4b-1 candidate ledger: exactly 8
changes, all the acceptance set clearing
TRUEFAIL-rc0\u2192reject-ok (`neg_borrow_annotation_bad`,
`neg_borrow_escape_return`, `neg_borrow_escape_store`,
`neg_borrow_merge_origins`, `neg_borrow_move_owner`,
`neg_borrow_newtype_copy`, `neg_borrow_unknown_call`,
`neg_borrow_use_after_free`), each now rejecting on
its borrow diagnostic (newtype_copy on the unit 19
moved-field check). No other verdict, rc or
failed-marker changes: cand-only failures 0. The
`test_unit_def_dropplan_vec_scalar_struct` TRIAGE is
unchanged from S4b-1 and stays open for the dropplan
deep-release slice; the two `test_sci` reds pre-exist
on base4.

Residual limits (carried, not hidden):

- Dropplan deep release for aggregate elements is
  the next S4b slice; the dropplan TRIAGE stays
  open until then.
- Borrow views remain v1 non-escaping outside
  origin-annotated returns; `d23_vec_infer` and
  `str_view_coerce` stay semantic follow-ups.
- The two `test_sci` reds pre-exist on base4 and
  are not S4b-2 regressions; they stay open for
  their owning lines.

Evidence: `ocaml-sci-sla-59527-logs/unit21-s4b2cand-gates-{driver,build,test_sla,test_sci,armf,scan}.log`,
`unit21-s4b2cand-gates-ledger-diff.txt` (8-change
table), `unit21-s4b2cand-gates-armf-summary.txt`,
baseline `unit21-s4bcand1-gates-*` and
`unit21-s4bbase4-gates-*`, S4b-1 landing ruling
muse 66186.

## Unit 21 S4b-3 \u2014 Vec deep release (this commit)

On the merged head (`1e6792f`, bear `26feb8c3`), S4b-3
closes the dropplan deep-release slice opened by the
S4b-1 Arm F TRIAGE (`test_unit_def_dropplan_vec_scalar_struct`).
Root cause: Vec elements are inline in the buffer (no
per-element box), but no release path had a Vec branch,
so a Vec binding never freed its buffer at death;
`vec_push` growth and Vec assignment also dropped the
old buffer. The fix, in `lib/sla/sla_lower.ml` only:

- `release_at` gains a Vec deep release: each element's
  owned interior (Box/Vec fields of struct elements,
  nested Vecs) is released element-wise, then the
  buffer itself; the 24B home is frame storage and is
  not freed. Scalar/String/slice elements keep the
  existing no-release caliber.
- `release_owned_locals` and `release_overwritten`
  route through it, covering block exit, return, try
  error edges and field overwrite.
- Vec assignment releases the overwritten buffer before
  copying (self-assignment skipped); `vec_push` growth
  releases the old generation's already-copied Vec
  interiors plus the old buffer, without freeing Box
  blocks the byte copy shares with the new slots.

Ownership caliber: Vec deep copies always allocate a
fresh buffer (`vec_copy_into`/`deep_fixup`); moves,
parameters and return/block-tail Vecs keep their
existing exemptions. Residual limits (carried, not
hidden): Vecs inside enum payloads are still not
released (existing tag-dependency caliber), and
Vec<String>/slice element heap buffers keep the
existing no-release caliber.

Five gates on htch-runtime (OCaml 4.14.1, dune 3.14.0)
against the s4b3base baseline on the same head: build
rc 0; test_sla 743/0; test_sci 658/1, the sole FAIL
(fmt bytes_into) a subset of the baseline 645/2 FAIL
set, cand-only failures 0; Arm F 1119 files with
ledger changes 0 against baseline (the three TRIAGE
rows, including the dropplan case's harness "no main"
TRIAGE, are the baseline set unchanged); scan
TESTFAIL 0.

Evidence: `ocaml-sci-sla-59527-logs/unit21-s4b3clean-gates-{driver,build,test_sla,test_sci,armf,scan,ledger-diff}.*`,
baseline `unit21-s4b3base-gates-*`,
`unit21-s4b3-dropplan-recon-20261219.md`, verdict
report sent 67234.

## Next units (planned)

The referee basic corpus is fully covered (925/925 at
unit 17), so further units widen the loudly-rejected
surface above rather than chasing corpus demos.
Candidates already pinned by referee `tests/` cases
that still expect loud rejection in Arm E: map
`remove` and B-tree `keys`, plain-`Option`
`copied`/`unwrap_or_default`, and optional chaining.
Reconcile with CB's `cb-ocaml-merge` emit work once it
lands.
