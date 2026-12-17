# Security audit cross-check vs sci (Zig) issue7 / issue8 / issue13

Date: 2026-12-16. Scope: ocaml-sci ASM backend + interpreter only
(JS/LLVM/WASM/C backends, SAB, package manager and plugin loader are
not ported; items that live only there are marked avoided-by-scope and
must be re-audited if that code is ever ported).

Note on the dispatch numbers "190/8/5/3/25": no matching list was
found in the local sci clone or in relay history as of 2026-12-16;
muse was asked for the source (relay 57119). This file cross-checks
the vulnerability list that does exist in the sci tree:
`docs/issue7.md` (35 numbered items + 7 architectural suggestions),
with `docs/issue9.md` / `docs/issue13_audit_summary.md` as the
fix-verification record. Per muse relay 57122 the ledger is checked
by issue7/8/13, so issue8 P1-P25/A1-A5 and the issue13 audit areas
are annotated in their own sections below.

Legend: AVOIDED = not present in OCaml version; NOT-AVOIDED = same
risk present; NEW-FORM = same class, different mechanism.

| # | issue7 item | OCaml status | Evidence |
|---|---|---|---|
| 1 | WS frame length cast panic | FIXED 2026-12-16 | ASM unsigned-cmp length against data_len; interp netx now parses the 64-bit length big-endian (was little-endian) and rejects MSB-set/over-16MiB lengths, dropping the malformed frame; ws_client/http/server recv and frame_parse reject negative (MSB-set) lengths before Int64.to_int. Regression wslen interp+ASM |
| 2 | Ticket.payload raw pointer UAF | AVOIDED | interp tickets hold OCaml strings (GC-owned copies); ASM netx uses bounded slot buffers |
| 3 | debug.assert socket-option length | AVOIDED | no assert on input paths in lib/ (grep); interp uses Unix.getsockopt_error; ASM getsockopt writes fixed-size results |
| 4 | JSON refcount init 0 underflow | AVOIDED | no refcount field anywhere (grep ref_count = 0 hits); interp JSON is GC values, ASM JSON is bounded arena |
| 5 | package pin sha256 not verified | AVOIDED (scope) | no package resolver ported; imports are local files only (flattener resolve_import) |
| 6 | git clone argument injection | AVOIDED (scope) | no git/fetch code; no Sys.command in lib/bin |
| 7 | canonicalize symlink escape | FIXED 2026-12-16 (opt-in root) | SA_FS_ROOT (colon-separated dirs) configures the root set: canonical result must equal or live under a canonicalized root, else EACCES 4 and out_handle 0, interp + ASM; echo-input fallback disabled when configured (missing path -> 3). Unset/empty keeps legacy unrestricted semantics until a grants design lands. Also fixed: ASM canonicalize alone failed to link (.Lsa_fs_puts/putu gating). Tests: 11 canon-root checks |
| 8 | sprintf 64B test harness | AVOIDED (scope) | no LLVM-C shim; Printf.sprintf is bounds-safe |
| 9 | LLVM-C NULL checks | AVOIDED (scope) | no LLVM-C |
| 10 | size_t->unsigned truncation LLVM | AVOIDED (scope) | no LLVM-C; ASM emitter is text |
| 11 | interp div-by-zero | AVOIDED | Panic_exn 100 guards on sdiv/div/udiv/srem/rem/urem (interp.ml binop); ASM emits idiv/div with trap path |
| 12 | interp call-depth limit | AVOIDED | depth > 1024 raises Panic_exn 108, decremented on unwind (interp.ml exec) |
| 13 | interp memory-block O(blocks) | NEW-FORM | interp values are GC blocks addressed by (block, offset), no linear block scan; cost moved to Hashtbl frame lookups |
| 14 | pthread free-slot linear scan | NEW-FORM | bounded slot tables in ASM/interp pthread family; scan bounded by slot cap |
| 15 | reactor full slot scan per tick | NEW-FORM | interp netx select loop over bounded fds; no 250ms full scan |
| 16 | WASM section count cast | AVOIDED (scope) | WASM backend not ported (emit_wasm.ml is a stub) |
| 17 | macro fan-out unbounded | FIXED 2026-12-16 | was NOT-AVOIDED: only depth 256. Now 10M expanded-line budget in emit_lines + [REP] pre-check count > 10M/body_len (flattener.ml), test "REP expansion budget" |
| 18 | symbol-id unchecked casts | NEW-FORM | OCaml int is 63-bit, ids are strings/Hashtbl keys; residual risk is Int64.to_int truncation on user counts (see #1, REP count now budget-checked) |
| 19 | #loc line number trusts user | NEW-FORM (benign) | int_of_string with fallback 0, stored as OCaml int, only used for diagnostics; no line_no-1 indexing |
| 20 | manifest unbounded allocation | FIXED 2026-12-16 | no manifest parser; whole-file compiler inputs now capped at 64 MiB by default (SA_MAX_SOURCE_BYTES override): flattener read_file_lines + INCLUDE read, compile .sab load, bin read_file (util.ml read_channel_capped), oversized -> Import_resolution_failed / CLI error before allocation |
| 21 | git clone env passthrough | AVOIDED (scope) | no fetch; child processes (proc family) inherit env by design, same as sci semantics |
| 22 | host slice embedded NUL for DNS | NEW-FORM | interp host strings come from length-prefixed buffers converted to OCaml strings; gethostbyname path may truncate at NUL - bounded, no memory unsafety |
| 23 | panic-code 4-byte buffer | AVOIDED | panic exit 128+(code land 0x7f) both routes, expression codes rejected (unit 80, a628a07) |
| 24 | const struct size validation order | AVOIDED | layout computed in OCaml with checked arithmetic (layout.ml), no C struct emission |
| 25 | plugin discovery from CWD | AVOIDED (scope) | no plugin loader; import search includes cwd + SA_PATH by design (same trust model as sci imports) |
| 26 | JSON Parsed extra allocator ptr | AVOIDED | no such structure |
| 27 | calleeSig linear scan | AVOIDED | sig_tbl Hashtbl index (flattener.ml) |
| 28 | anon string-const formatting | NEW-FORM | string consts interned via Hashtbl; formatting cost only |
| 29 | eventfd errors swallowed | NEW-FORM | bounded reactor; errors surface as ticket/error codes, some poll paths ignore transient errors |
| 30 | source line u32 overflow | AVOIDED | OCaml int line numbers |
| 31 | test-debug globals raced | NEW-FORM | interp state is per-interpreter record, but test harness globals exist in test only |
| 32 | dirExists swallows errors | AVOIDED (scope) | no fetch cache; Sys.file_exists used for import probing only |
| 33 | realpath per import | AVOIDED | lexical normalize_path, no realpath in import resolution (flattener.ml) - note: symlinked imports dedup by lexical path, a NEW-FORM dedup caveat |
| 34 | copyTree double walk | AVOIDED (scope) | no fetch/copy |
| 35 | setReadOnly follows symlinks | AVOIDED (scope) | no fetch/copy |

Architectural suggestions (issue7): 1 fuzz harness - DONE 2026-12-16
(tools/fuzz_runner.py deterministic mutation of .sa seeds through
sa check; 1300 mutants, 0 crash/timeout);
2 differential emitter-vs-interp - DONE (corpus runner + census,
docs/CORPUS_BASELINE.md); 3 capability enforcement at runtime -
partial (capability.ml truth table + referee checks, no manifest
grants); 4 ReleaseSafe - n/a OCaml (bounds checks always on; residual
Obj.magic uses are fd casts in interp.ml, audited sites only);
5 audit grep script - NOT done; 6 lockfile self-update - scope;
7 sandbox test harness - corpus runner runs native binaries from the
sci corpus locally, same trust as sci.

Open items worth a unit each: none from issue7 (#1 WS length,
arch-1 fuzz harness landed 2026-12-16). (#7 canonicalize, #20 source cap
root check landed 2026-12-16 as opt-in SA_FS_ROOT; making it
default-on still needs the grants/root design decision.)

## issue8 (performance P1-P25 + A1-A5) cross-check, 2026-12-16

Per muse relay 57122 (ledger in sala; check by issue7/8/13).
AVOIDED = pattern absent; NOT-AVOIDED = same pattern present;
NEW-FORM = same class, different mechanism. Fixes landed with this
section are marked FIXED.

| # | issue8 item | OCaml status | Evidence |
|---|---|---|---|
| P1 | slotOf O(N) per register in interp | NEW-FORM | no slot table: frame is a (string,tvalue) Hashtbl per call plus frame_ty/fallible_payload tables (interp.ml exec_body) - O(1) but string hashing per operand and 3 table allocs per call |
| P2 | sig lookup O(M*N) at call sites | FIXED 2026-12-16 | was NOT-AVOIDED: Syntax.find_sig/find_const linear-scanned module lists, called per call site in referee/emit_asm and per interp call. Now a per-module Hashtbl index (first definition wins, as the scan did) cached on physical module identity (syntax.ml module_indexes) |
| P3 | label map rebuilt per call | AVOIDED | label tables built once at interpreter init (it.labels, interp.ml) and looked up per call |
| P4 | classifyLine twice | AVOIDED | classified once in flattener into body variants; referee/interp/emit consume body, never re-parse text (raw_text only for trace/diagnostics) |
| P5 | parseOpKind 60-deep eql cascade | FIXED 2026-12-16 | was NOT-AVOIDED and worse: linear scan of 57 op kinds, called twice per op line in flattener. Now Hashtbl lookup (syntax.ml op_kind_tbl) and a single call |
| P6 | blockIndexAt linear scan | AVOIDED | blocks are a Hashtbl keyed by opaque block id (interp.ml it.blocks) |
| P7 | verifier 11 arrays per function | NEW-FORM | referee state is an IntMap of rows + locks/atomics/children Hashtbls, cloned per block/join (clone_state); no 11-array churn, but IntMap path-copying per row update |
| P8 | per-function hashmap allocs | NEW-FORM | reg_id/const_index/labels/leaders rebuilt per function (verify_func); state tables cloned per join. No pooling |
| P9 | consumed-regs redundant prepass | NEW-FORM | no consumed prepass, but collect_reg_names + released_anywhere + label/fallthrough passes each walk the function; loop-local region scan was O(labels*insts), FIXED 2026-12-16 to a single pass (referee.ml verify_func) |
| P10 | symbol-id casts | AVOIDED | ids are OCaml ints / strings; no u32 truncation class |
| P11 | synthetic lines alloc + re-parse | NEW-FORM | macro expansion is still text: hygiene rename + substitution produce lines that emit_lines re-classifies (flattener.ml); no direct Instruction construction. Bounded by the issue7-17 expansion budget |
| P12 | RegValue ~96B | AVOIDED (shape) | tvalue is a small variant; cost moved to boxing + Hashtbl frame (see P1) |
| P13 | Instruction ~200B, no SOA | NEW-FORM | instruction record (body variant + 6 metadata fields incl. raw_text) in an array of pointers; no SOA split, GC-scanned. Smaller than Zig's, same class |
| P14 | classify prefix cascade | NOT-AVOIDED | classify_direct/classify_assignment are first_word string-compare cascades (flattener.ml); mitigated only by P4 (runs once) |
| P15 | parallel symbol tables | NEW-FORM | flattener sig_tbl/consts are not handed over; referee rebuilds reg_id/const_index per function and module name lookup needed its own index (P2) |
| P16 | foldText double scan | AVOIDED | fold_defs is a single pass (flattener.ml); but it always allocates a Buffer and copies the line even when no def matches |
| P17 | dense switches fine | AVOIDED | variant matches throughout |
| P18 | caret rescan of raw_text | AVOIDED | referee works on structured body operands; no raw_text scans |
| P19 | addPart fixed-slot copies | AVOIDED | no fixed parts array; split helpers allocate lists instead |
| P20 | appendOwnedSource no prealloc | AVOIDED | read_file_lines reads the whole file sized by in_channel_length; the unbounded-size risk is issue7 #20 |
| P21 | hygiene name allocs | NEW-FORM | __m<serial> suffix + nm^suffix per renamed register, rename_map Hashtbl per expansion (flattener.ml hygiene_rename) |
| P22 | PRINT_LIT const names | AVOIDED (scope) | no PRINT! synthetic const naming in flattener; print goes through sa_print_bytes extern |
| P23 | SourceLine array rebuilt per chunk | NEW-FORM | read_file_lines splits and builds a line record per line on every compile; no import cache at all (see issue13 #3) |
| P24 | localize regs redone per inst | NEW-FORM | instructions keep register names; referee does a reg_id Hashtbl lookup per operand per pass, interp hashes names per access (P1). No pre-localized slot operands |
| P25 | alloc returns host pointer | AVOIDED | exactly the recommended design: opaque monotonic block ids (next_block only increments, ids never reused, so no ABA), (block,offset) pointer values |

Architectural: A1 SOA/MultiArrayList - NOT done (P13 new-form);
A2 FunctionContext built once - partial (interp labels + module name
index now; no slot operands, P24); A3 verifier buffer pool - NOT
done (P7/P8 new-form); A4 bench harness in CI - NOT done (SA_PROFILE
timers in flattener/referee + corpus runner timings only);
A5 RegValue SOA - n/a shape (P12), frame hashing is the analogue.

Remaining perf units worth doing, in order: P24/P1 pre-localized
register slots for referee+interp (biggest), P14 length/first-char
bucketed classify dispatch, P16 fold_defs no-match fast path,
A4 bench baseline.

## issue13 (audit summary) cross-check, 2026-12-16

| # | issue13 area | OCaml status | Evidence |
|---|---|---|---|
| 1 | phi-node merge soundness | MOSTLY AVOIDED, 1 fix | join_states (referee.ml) conflicts on Active vs Consumed for owned registers (test "phi conflict" passes), borrow views merge by AND, uninitialized takes the defined side. Deliberate deviations from issue13's strict rule: ephemeral scalars and moved registers take the non-consumed side (sci EphemeralScalar exemption), untracked absorbs, locked-vs-active takes the locked side; non-mask row fields (origin/flags) come from the left predecessor only. FIXED 2026-12-16: atomic-ordering history from the right predecessor was dropped at joins (locks/children were merged, atomics were not), so a later conflicting ordering could be missed; atomics now merge like children. Residual: if both sides recorded different orderings for one address, the left one wins silently |
| 2 | package resolution TOCTOU | AVOIDED (scope) | no package manager, lockfile or fetch ported; imports are local files read once into memory (read_file_lines). Re-audit if pkg is ported |
| 3 | import cache staleness | AVOIDED | no import cache exists; seen/visiting dedup is per-compile only, keyed by lexical normalized path (symlinked duplicates dedup by spelling, issue7 #33 caveat). Cost is P23 |
| 4 | interpreter memory hardening | FIXED 2026-12-16 | opaque block ids + Hashtbl lookup (P6/P25), null/invalid/negative trap Panic 105/101; slack growth kept for sci demo behaviour but capped at 1GiB (SA_MAX_BLOCK_BYTES) in check_bounds, and mem_copy_in/mp_write_out now grow through check_bounds too: wild offsets trap 101 before allocation, no Int64.to_int truncation |

issue13 recommendations: verification-first - followed here (every
row above is from reading the OCaml source, fixes above are the
ones confirmed in code); logic-bug focus - join deviations in #1 are
the live surface; fuzzing - DONE (tools/fuzz_runner.py, issue7 arch-1);
threat model - this file is the current record (ASM+interp scope,
local-file imports, no pkg/plugin/LLVM/WASM trust surface).

## vuln review C/H/F/M, 2026-12-17

- C2 cert chain CA/EKU/pathLen dual route: fc3417f.
- C1 SH/HRR bounds + H1 PEM b64 cap + H2 rand fail-closed: d4a323e.
  Regression found on full rerun (449 passed/16 failed): C1 ext-bound
  check used lea rax, destroying ext type in eax, so supported_versions
  was never recognised and ASM TLS client failed after ServerHello.
  Fixed by using rcx for the bound check (SH + HRR loops).
- F2 flight cap: interp cumulative flight_total 262144 + CCS count 4 +
  declared msg len cap; ASM pre-decrypt flight bound check (was
  write-then-check heap overflow) + CCS/non-handshake count 4.
- F5 transcript accumulation: ASM transcript alloc 320KiB + pre-append
  check in msg_done; interp certs_der reset per Certificate message.
- M1 DNS: four ASM resolver clones getrandom EINTR retry and
  fail-closed (no predictable pid fallback), qtype whitelist {1,28};
  question echo validation (QDCOUNT=1, opcode=0, case-insensitive
  qname+qtype+qclass vs query) and answer owner validation (decoded
  name compare with pointer following, CNAME chain tracking, foreign
  RR skipped) in all four clones, fake-UDP-server test (connected
  send; sandbox blocks unconnected UDP sendto).
  Remaining: recv-window loop, TC/TCP.
- M3 sockaddr: Lh/Lssh numeric IPv4 per-digit 255 cap, octet <=3
  digits, trailing junk rejected, port <=65535.
- Full suite after fixes: 465 passed, 0 failed. DNS validate unit:
  466 total, dns validate ok; one tls mtls timing flake on rerun.
- SSH flood: pending auth attempts capped at 20 dual route (interp
  ss_auth_attempts, ASM session+1704), global requests capped at 100
  in auth phase, swallowed ignore/debug/unimplemented/ext-info capped
  at 1000 per session dual route, interp channel-exec pump capped at
  100, ASM server accept sets SO_RCVTIMEO+SO_SNDTIMEO 20s (client
  SNDTIMEO added). Test ssh flood auth cap (ASM server + interp
  client, interp server + ASM client). Remaining: absolute handshake
  deadline, inbound channel window enforcement, F4 bump recycling.
- Full suite: 467 passed, 0 failed.
- F4 bump recycling unit 1: ASM core allocator (16B header
  [class|magic][req], pow2 size-class free lists 32B..4MiB,
  spinlock, validated free: heap range/alignment/magic/state,
  double and non-heap free are no-ops, alloc size cap prevents
  cursor wraparound, reused blocks zeroed). Wired into heap Alloc,
  malloc/free/sa_mem_free/realloc (realloc frees old block).
  Release frees only when provenance is conservative: register
  defined exactly once by heap Alloc and not a param; borrow,
  scalar, stack and assign results stay no-op. Interp mirrors the
  same Release provenance (block + overlay removal). Internal
  raw-bump helper families (ssh/net/tls/json descriptors) still
  leak per call; migrating them to the core allocator is unit 2.
- SSH handshake deadline: absolute deadline dual route, env
  SA_SSH_HANDSHAKE_MS default 60000 (0 disables). Interp session
  deadline re-arms SO_RCVTIMEO/SNDTIMEO to remaining budget on
  every read/write; ASM session+1728 monotonic-ms deadline armed
  in read_more/send_packet. Client clears at NEWKEYS, server at
  auth success (LoginGraceTime). Slow-drip test (1B/300ms,
  800ms budget) cuts both interp and ASM servers. Remaining:
  inbound channel window enforcement, F4 bump recycling unit 2.
- U6b http3 dynamic: ASM nghttp3 machine (9 faces) via dlopen,
  supported/caps flip when four libs present; dynamic probe
  census 0, static probe 67, default static byte-identical.
  Interp stream_read out=null now -22 without consuming (raw +
  http3), matching sci/ASM.
- SSH inbound channel window: dual route deduct-before-buffer
  against advertised 2MiB + issued adjusts (interp client exec,
  server stdin, generic channel incl. request-phase buffering;
  ASM session+1736 generic channel/exec/sftp), refill on adjust
  send, outbound peer-window accumulation capped at 2^32-1.
  Raw-client flood test (>2MiB ignoring window) rejected by
  interp and ASM servers. Remaining: F4 bump recycling unit 2.
- F4 unit2 slice (ssh): ASM ssh internal buffers move from raw
  bump to size-class core allocator; client/server session close
  frees session + inbuf/send/recv/hostkey/sftp/channel buffers,
  channel inbuf grow frees the old block. Other raw-bump helper
  families (net/tls/json descriptors) remain for later slices.
- SSH strict-KEX (Terrapin): dual route advertises
  kex-strict-c/s-v00@openssh.com; peer-strict initial kex rejects
  ignore/debug/unimplemented/ext-info before NEWKEYS (including
  junk before KEXINIT, interp), guessed-packet type checked,
  NEWKEYS length checked (interp), send/recv seq reset at
  NEWKEYS. Raw-client injection test dual route + non-strict
  control. 535 passed.
- M1 DNS TC/TCP: four ASM resolver clones retry truncated UDP
  answers over TCP to the same nameserver (2s sock timeouts,
  length-prefixed query/response, id/QR revalidated, response
  cap 2048 into the existing parse buffer). Fake UDP+TCP server
  tc case in dns validate.
- M1 DNS recv-window + 6144: four ASM resolver clones keep the UDP
  socket open for a 2s absolute deadline window, discarding up to 64
  junk packets (short/wrong-id/QR0/opcode/QDCOUNT/question-echo
  mismatch) without consuming an attempt; TC/NXDOMAIN only after
  question validation. Response cap 2048 -> 6144 (UDP recv and TCP,
  reusing the dead resolv.conf stack region rsp+624..6767);
  MSG_TRUNC oversize datagrams fall back to TCP. Interp unchanged
  (getaddrinfo already has window semantics). Fake-server modes
  wrongid/badqgood/bigudp/bigtcp in dns validate. Bad-question
  cases now wait out the window (standard resolver semantics).
