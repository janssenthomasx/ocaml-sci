(* Single source of truth for the compiler version and the
   cache epoch (AL, 2026-12-24).

   [version] below is the ONLY definition of the compiler
   version in the tree: the [sa] driver banner, the backend
   (SA) cache key, the SLA defcache envtag and every other
   reference derive from it.  Do not hard-code the version
   string anywhere else; grep for the literal must find it
   only here.  (dune-project carries no package version for
   the same reason.)

   The version is a built-in constant, never read from the
   environment: a user who upgrades or downgrades SLA must
   not be served cache entries minted by another version,
   and an env override would let a stale cache masquerade
   as current.  Negative tests inject a different version
   through the [_of] / [_with] parameterised helpers, not
   through the environment.

   [cache_epoch] is the cache-invalidation generation: bump
   it whenever cache semantics or emitted output change in
   a way that must orphan every existing cache entry even
   though [version] did not move (or vice versa).  Version
   or epoch mismatch rekeys / falls back to whole; a stale
   entry is never reused. *)

let version = "0.1.0"

let cache_epoch = 67 (* slabob r9n Vec<&T> borrowed-element container (2026-12-28): [Vec<&Mesh>] family (bob cli.rt:698, csg [Vec<&Poly>], export [Vec<&'static str>]/[Vec<&str>], [&Vec<&Mesh>] parameters) modelled with pointee-pointer slots (16-byte pair for [&str]), the container never drops the pointee, and a file:line lifetime-downgrade warning at each borrow store (push/insert/array literal); index/get/first/pop/remove/iter/clone/eq/contains/clear/insert, slice-of-refs [&[&Mesh]] and array-of-refs [[&t]]/[&str; N] forms, double-borrow field reads and borrowed for-binder aliasing; [&mut] storage/return freeze unchanged, value push into [Vec<&T>] loud; epoch 66 was slabob r9n merge z1+z2 + first_chunk/and_then + shader cap (2026-12-28): zig-full z1 supertrait/derive-ord/union and z2 imported macro/original precedence/supervised trap merged over the r9m head (frontend expansion only, no SA backend change; the z2 precedence regrouping is why this bump is owed), [first_chunk]/[last_chunk] length binding (const turbofish / expected [Option<&[T; N]>] propagated through [and_then]/[map] closure bodies / [Some] binder uses incl. [u64::from_le_bytes] of the binder / let-bound later match; runtime length check, tail view, [&mut] payload rattle downgrade warning with native freeze unchanged, readonly upgrade and unbound length loud) for bob uv.rt:252 [get(..).and_then(|x| x.first_chunk())], integer [from_le_bytes]/[from_be_bytes]/[to_le_bytes]/[to_be_bytes] modelled, and the BEAR shader caliber (shader execution via an extern entry holding [@capability(gpu)], no cap loud refusal, GPU handle never a raw ptr, gpu token frontend-checked only with a file:line downgrade warning until the SA cap contract gains [cap_gpu]); bob whole-program first wall moves past uv.rt:252 and_then/first_chunk to Vec of references (cli.rt:698 [Vec<&Mesh>] family, main.rt:1:1 inlined); epoch 65 was slabob r9m merge z3 + try_into (2026-12-28): zig-full z3 collect/Bytes/GrowVec/std wrap/shader-SAB inventory merged over the r9l head, and [try_into] target binding (turbofish / expected [Result] / [Ok]-binder use / let-bound later match / source identity) for slice-to-array-borrow (runtime length check, modelled [TryFromSliceError]), integer-to-integer (range check, [TryFromIntError]) and identity ([Infallible]) conversions, chunk iterators type their slice views in mono, a [&mut] payload is a rattle downgrade warning with the native freeze unchanged, readonly-to-[&mut] upgrade and unbound targets stay loud; epoch 64 was slabob r9l get_mut &mut payload (2026-12-28): [Vec]/slice [get_mut(i)] is [Option<&mut T>] in mono inference and lower static type/payload (bob render/draw.rt:618 [while let (Some(l), true) = (out.get_mut(j), ..)] then [l.put(i)] through [Put]'s [&mut self]; the payload was typed [Option<&T>] so trait dispatch rejected the mutable place as a [&Vec] receiver), a rattle-compat [&mut] branch result rides a ptr slot with a downgrade warning (native freeze unchanged), and match-arm release no longer frees a [&]/[&mut] payload binder's borrowed pointee; readonly [get] binder against [&mut self] stays loud; epoch 63 was slabob r9j turbofish assoc + try_reserve_exact (2026-12-28): builtin container turbofish [Vec::<u8>::new()] (bob render.rt:5394) decodes through mono/async/lower so the element type rides the encoded qualifier, [Vec] reserve_exact/try_reserve/try_reserve_exact really reserve bounded to a 32MiB buffer (exact forms grow to exactly len+additional below the bound; bob's 1<<26 u8 reservation at the 8-byte slot stride would exceed the SA heap arena) with a downgrade warning that allocation failure aborts instead of returning Err (TryReserveError payload a u64 word), and [capacity()] reads the home capacity; epoch 62 was slabob r9h float suffix + slice-param gen-ann + Vec<f32> (2026-12-28): [0.0f32] keeps its suffix type through lexer/parser/AST so generic [filled<T>] binds [f32] not [f64], a slice parameter no longer annotates a generic-call binding as [&[T]] (bob render.rt:5226 [out.put(row)] after [store(&mut row, ..)]), and [Vec<f32>] elements lower in 8-byte slots stored/loaded at f32 width; epoch 61 was slabob r9f span_mut place inline (2026-12-28): rattle-compat span_mut(lo, hi) on a Vec/array/slice place inlines to a bounds-checked mutable element-range slice view with a downgrade warning (bob render.rt apart(a.span_mut(o, o.plus(n)), ..) and let g = far.span_mut(0, n)), &mut [T] parameters take slice views through a caller pair slot, f32 slice elements allowed, readonly slice views against &mut [T] reject loudly, user-struct span_mut and &mut return/field storage stay frozen; epoch 60 was slabob r9e unary-cast precedence (2026-12-28): under @rattle_compat a prefix unary binds tighter than as, so !point as u32 is (!point) as u32 and deref-cast groups as (deref k) as i32 (bob mesh.rt rings.put tuple field inferred i1 against u32 before); plain SLA grouping unchanged; epoch 59 was slabob r9d nested plain-closure capture (2026-12-28): a dyn Fn closure capturing a let-bound plain closure literal models the capture as an inner dyn Fn (fn, env) pair stored in the outer environment slot (recursive helper synthesis, definition-point closure-scope snapshot, downgrade warning at the coercion site); epoch 58 was slabob r9 merge (2026-12-28): A2 generic-method bare-T expected binding when T appears in a parameter (fail Vec::new), B2 iterator any/all/position terminals + for-head adaptor combinations (enumerate/zip/chain/step_by), C2 std small surface (Option is_some_and/cloned, Vec retain, collect, elapsed/chunks/copy_from_slice/binary_search/into_bytes/as_flattened/to_vec/starts_with/is_ascii_digit); epoch 57 was slabob r9 tuple int-field expected coercion (2026-12-28): generic check_compat reads a generated tuple/pair struct whose fields differ only by integer/float width as the expected tuple (unannotated let mut pi = 0 infers i32 inside a usize-first tuple argument; rewrite converts field by field, lowering coerces Prim field stores; wrong fields stay loud); epoch 56 was slabob r8c GHA fix round 3 (2026-12-28): heterogeneous tuple literal inference in mono (Box/Rc tuple payload for programs skipping the async transform), &str parameter marker (pstr) so a borrowed string pair passed onward is not a unit-18 move, async type-alias expansion for fully-declared RHS + Mutex element cross-use hint from a later &Mutex<T> call argument; epoch 55 was slabob r8c GHA fix round 2 (2026-12-28): aggregate deep copy clones Box/RefCell blocks instead of aliasing (recursive-enum Box<Expr> argument-temp free), String::from tuple inference for Box tuple payload, &slice is the slice value, stored &mut tuple field borrow word under rattle-compat warning + Mutex tuple &/&mut field inference; epoch 54 was slabob r8c GHA fix (2026-12-28): prelude env_args unsafe raw reads, move-closure parse, Box/Rc tuple-literal payload struct, Box::new(Vec::new()) push-refined element, stored &mut Vec deref/index, dyn Fn &mut-param capture borrow word + env param borrow + let-probe narrowing (s4d derive marker validation restored, fn-item plain closure), SIMD f32 lane comparison widening, match Box/RefCell binder aliasing (no double release); epoch 53 was slabob r8c merge (2026-12-28): at/far place inline + by-value deref downgrade, Box aggregate payload + env::args/thread::scope serial/fstat, dyn Fn (fn,env) pair handle + call_indirect, AtomicUsize/Ordering slot + SIMD max/min/clamp + u128 Strict/bytes; epoch 52 was slabob r8a GHA fix round 4 (2026-12-28): pure unanchored integer-literal combinator results take the i32 default mono already registers (ok_or(9), ok_or_else(|| 9), map(|x| 42), map_err(|e| 9)) instead of lower rejecting what mono accepted; epoch 51 was slabob r8a GHA fix round 3 (2026-12-28): Option<&mut T> payload binder env type is the pointee elem like every ref_slots registration, so *p = v through as_mut stores to the pointee instead of hitting the &mut field freeze; epoch 50 was slabob r8a GHA fix round 2 (2026-12-28): heterogeneous tuple-let is rattle-only and yields to an array reading when one element type fits (native [1, true] / [1.5, 2] rejections and [1i64, 2, 3] slice coercion restored), generic-method expected binding skips a bare -> T return (return-only blocker loud again), type-alias RHS mentioning undeclared opaque names keeps its written form (tuple alias over cross-module Real stays opaque), tuple-pattern index over the generated tuple struct lowers as the numeric field, Option<&mut T> payload binds scoped to the match arm (as_mut); epoch 49 was slabob r8a GHA fix (2026-12-28): instantiate_fn marks fn_started only after resolution and the &mut-return freeze check, so the speculative let-lookahead scan cannot poison the started set and crash the real rewrite with Not_found; a concrete generic &mut-return instantiation now surfaces the freeze rejection; epoch 48 was slabob r8a io wall (2026-12-28): std::io/fs modelling (io::Result<T> alias, File/OpenOptions/write_all/read_to_end/stdout/stderr/stdin, Error raw_os_error/kind), std misc (thread available_parallelism/sleep, time Instant/Duration, process::exit downgrade warning, NonZeroUsize), Result/Option combinators rattle-only (map/map_err/and_then/unwrap_or_else/expect/as_ref/as_mut/ok/err/filter/ok_or/map_or/and/or/or_else/cloned), type-alias expansion, mem replace/take/swap, Cell get/set/take/replace, at_mut/far_mut place inline (no &mut return), glob-import fixpoint + explicit-over-glob, generic expected/let lookahead, Deref coercion, zip/rev for, String push/push_str, str::from_utf8, unit-struct values, heterogeneous tuple lets, uninitialized-let type lookahead; bob whole-program first wall moves from cli.rt:439 io::Result arity deep into mono (last local probe: at argument Option<u64> vs u64); epoch 47 was slabob r7 merge GHA fix (2026-12-27): generic struct-literal type-argument inference (r7c) is rattle-only, plain SLA needs-type-arguments rejection restored; epoch 46 was slabob r7 merge warning file (2026-12-27): parse-time downgrade warnings name their module file and dedup per file; epoch 45 was slabob r7 merge warnings+Place (2026-12-27): lifetime-only generic application [Place<'a>] resolves to the plain struct (forward declarations included), qualified builtin handles [std::rc::Rc<T>]/[std::sync::Arc<T>] read as bare Rc/Arc, and downgrade/proof-omission warnings now cover lifetime drops, ensures/requires/ghost skips, eprintln/eprint stdout and SIMD scalar fallback (default on, --quiet off); bob whole-program first wall moves past read__Place and Rc to std::io::Result<T> arity; epoch 44 was slabob r7 merge r7b+r7c+r7f (2026-12-27): const arrays/u128 div-rem/SIMD scalar fallback/lifetime impls (r7c) merged; epoch 43 was slabob r7 merge r7b+r7f (2026-12-27): dyn Fn defunctionalization + generic method mono (r7b) merged over r7a/d/e/f chain; epoch 42 was slabob r7f (2026-12-27): array [.map] expansion in the async transform (literal/repeat/array-typed receivers, constructor/assoc-fn values like [Mutex::new] and plain fn names, per-element substitution with pure-copy/multi-use rules) + Mutex tuple field inference across use sites ([Vec::new()] field type from a later guard assignment/push in the block, conflicting hints loud) + split_at_mut/tuple-index/array-of-tuple classification; bob whole-program first wall moves past render.rt:496 map(Mutex::new) to mono generic type read__Place not declared; epoch 41 was slabob r7e (2026-12-27): Mutex<T> non-scalar elements (tuple/Vec/String/Result/struct payload in a generated Rc holder, guard field/index/method passthrough, try_lock Ok(guard)/Err with real non-blocking acquire, into_inner, &Mutex receivers, loud uninferrable/unknown-method boundaries; bob whole-program first wall moves past cli.rt:839 Mutex tuple to render.rt:496 map(Mutex::new) element inference); epoch 40 was slabob r7d (2026-12-27): qualified trait paths in impl heads ([crate::text::Piece]/[self::]/[super::]/[super::super::]) resolve to the declared trait mangled name in the whole-program module resolver; std-module qualified traits ([fmt::Display]) keep the modelled-std fallback, unresolved local paths reject loudly under their qualified name, inline-module primitive impl targets keep their primitive name; bob whole-program first wall moves past lang.rt Piece; epoch 39 was slabob r7a (2026-12-27): borrow-return proof proves diverging arms from callee bodies (module-mangled never fns like at__out_of_range), declared same-name returning fns no longer pass by name; bob whole-program first wall moves past at.rt Span to lang.rt qualified trait Piece; epoch 38 was slabob r6 GHA fix (2026-12-27): while-let extended patterns and multi-bound type parameters are rattle-only, plain SLA rejections restored; epoch 37 was slabob r6 whole-program parse face (2026-12-27): match-arm assignment, unit type/value, let-else enum/array, closure mut/ref/tuple params + return annotation, char, while-let tuple/ext patterns, rev range, float suffix, derive Copy &str/ref fields, lifetime-only type args, block expr, nested array type (rattle), assoc-const brace, generic methods parse, constructor/assoc-fn values, struct destructure let, ghost/ensures skip, simd_swizzle placeholder, turbofish assoc call, nested/qualified ref impl targets, chained tuple fields, u8x32 SIMD name, const-eval step limit 64M; bob whole program parses all modules, first wall is lowering at::Span reference return; epoch 36 was slabob r6 const-eval merge c899884 (2026-12-27): const fn/const generic/const tuple-field array length + u128 pack/message subset for bob t!/w!/m! changes accept surface and emitted SA; epoch 35 was slabob r6 GHA fix (2026-12-27): bare [_] match arm is plain wildcard again (non-enum/computed scrutinee rejected, exhaustiveness checked), mono arm_env skips [_] struct-variant field, lexer [@import] token path keeps glob [/*] segment; epoch 34 was slabob r6 merge (2026-12-27): r5d mod cross-module + P1 face and slice-rest binder merged with r5a; epoch 33 was slabob r5a GHA fix (2026-12-27): never-return analysis (call to a returning function no longer drops following statements), &mut downgrade-return rejection, using-ext primitive chain inference change emitted SA / accept-reject surface; epoch 32 was bear sync 2a82854 (2026-12-27): SA wasm/C backends, DCE (whole-mode default full), cap contract, sdiv wrap, tick/word-copy/bool-tag/exn widen change emitted output; epoch 31 was cold32 vcopy pre-decide (2026-12-26): vec_copy_into pre-decides to the registered __sla_vcopy helper instead of expand-and-rollback (cold31 audit site 3, cold30 method), changing emitted SA shape (temporary numbering); epoch 30 was framed B route (2026-12-26): sla build --framed opt-in client (crate field = derived namespace) + --emit obj in-process crate mangling aligning build-sla --object; epoch 29 was zig-copy face4 async/go/Chan/select
   (2026-12-26): go/supervised spawn, blocking Chan<T>,
   select, tuple types/destructuring and the frontend
   go/Chan runtime change accept/reject surface and
   emitted SA shape; epoch 28 was dyn payload drop
   (__BtDyn_ fat-pointer release calls the per-trait drop
   fn); epoch 27 was face1 parser, epoch 26 was face6 zig
   stdlib copy, epoch 25 was face8 cap/extern; epoch 24
   was face7 decl-target materialization; epoch 23 was
   face5 zig-copy (@check_hook J-5 + @derive spellings);
   epoch 22 was the C14c double-free fix: Vec assignment
   clears the destination buffer word after the overwrite release so [vec_copy_into] does not free
   the old root a second time; epoch 21 was cold30: copy_aggregate
   pre-decides to the registered deepcopy helper instead of
   expand-and-rollback, changing emitted SA shape (temporary
   numbering); epoch 20 was corpus-ownership merge (2026-12-26):
   fixed-array indexed aggregate field copy no longer marks the
   source element moved (3ee42789), changing accept/reject
   surface; epoch 19 was RefCell sync: BEAR
   84cfc5912 + 3f4637f0 dynamic-index borrow aliasing and
   inline RefCell borrow conflicts / deref writeback change
   accept/reject surface and emitted SA shape for deref
   cases, so older entries must not false-hit; epoch 18 was
   cold26 dispatch sort: the
   [sla build] Exe fork pool now dispatches units largest-first
   (same entry-bytes key as the build-sla/build-asm batches;
   results re-sorted by original index, so link order and
   emitted output are unchanged) -- bumped per unit convention
   so older entries never false-hit across the change; epoch 17
   was BG unsafe transparency, epoch 16 the unsafe boundary
   (raw-pointer dereference / raw memory access / C-string scan
   / pointer arithmetic require an [unsafe] block), epoch 15
   the BEAR sync merge (bear-ocaml-asm 43233c55) *)

let version_string = "ocaml-sci " ^ version

let cache_tag_of ~version ~epoch =
  version ^ "+epoch" ^ string_of_int epoch

let cache_tag = cache_tag_of ~version ~epoch:cache_epoch

(* Plaintext label segments for cache-key / envtag preimages
   (BEAR shape): [sla_version=<v>] on the SLA side,
   [sa_version=<v>] on the backend side, each followed by
   its epoch label, placed after the build fingerprint and
   before the switch list so the preimage stays auditable
   before digesting. *)
let sla_version_label_of v = "sla_version=" ^ v

let sla_epoch_label_of e = "sla_epoch=" ^ string_of_int e

let sa_version_label_of v = "sa_version=" ^ v

let sa_epoch_label_of e = "sa_epoch=" ^ string_of_int e

let sla_version_label = sla_version_label_of version

let sla_epoch_label = sla_epoch_label_of cache_epoch

let sa_version_label = sa_version_label_of version

let sa_epoch_label = sa_epoch_label_of cache_epoch

(* Plaintext stamp persisted in cache file headers so a
   human (or a loader) can see which version+epoch minted
   an entry without recomputing the envtag digest. *)
let sla_cache_stamp_of ~version ~epoch =
  "sla=" ^ cache_tag_of ~version ~epoch

let sla_cache_stamp =
  sla_cache_stamp_of ~version ~epoch:cache_epoch
