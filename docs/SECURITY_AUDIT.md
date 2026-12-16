# Security audit cross-check vs sci (Zig) issue7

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
fix-verification record. `docs/issue8.md` P1-P25 is a performance
list, not vulnerabilities, and is not annotated here.

Legend: AVOIDED = not present in OCaml version; NOT-AVOIDED = same
risk present; NEW-FORM = same class, different mechanism.

| # | issue7 item | OCaml status | Evidence |
|---|---|---|---|
| 1 | WS frame length cast panic | NEW-FORM (bounded) | ASM checks cmp 126/65535 before length bytes (emit_asm.ml ws send paths); interp netx clamps payload to available bytes, but 64-bit frame length goes through Int64.to_int truncation (interp.ml sa_netx_recv_ticket) - no OOB, possible mis-frame |
| 2 | Ticket.payload raw pointer UAF | AVOIDED | interp tickets hold OCaml strings (GC-owned copies); ASM netx uses bounded slot buffers |
| 3 | debug.assert socket-option length | AVOIDED | no assert on input paths in lib/ (grep); interp uses Unix.getsockopt_error; ASM getsockopt writes fixed-size results |
| 4 | JSON refcount init 0 underflow | AVOIDED | no refcount field anywhere (grep ref_count = 0 hits); interp JSON is GC values, ASM JSON is bounded arena |
| 5 | package pin sha256 not verified | AVOIDED (scope) | no package resolver ported; imports are local files only (flattener resolve_import) |
| 6 | git clone argument injection | AVOIDED (scope) | no git/fetch code; no Sys.command in lib/bin |
| 7 | canonicalize symlink escape | NOT-AVOIDED | sa_std_fs_canonicalize = Unix.realpath with no sandbox-root check (interp.ml); ASM same semantics. No grants-root concept exists yet, so same caveat as Zig |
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
| 20 | manifest unbounded allocation | NEW-FORM | no manifest parser, but read_file_lines / bin read_file read whole source files unbounded (flattener.ml, main.ml) - a huge .sa file OOMs the compiler |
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

Architectural suggestions (issue7): 1 fuzz harness - NOT done;
2 differential emitter-vs-interp - DONE (corpus runner + census,
docs/CORPUS_BASELINE.md); 3 capability enforcement at runtime -
partial (capability.ml truth table + referee checks, no manifest
grants); 4 ReleaseSafe - n/a OCaml (bounds checks always on; residual
Obj.magic uses are fd casts in interp.ml, audited sites only);
5 audit grep script - NOT done; 6 lockfile self-update - scope;
7 sandbox test harness - corpus runner runs native binaries from the
sci corpus locally, same trust as sci.

Open items worth a unit each: #7 canonicalize root check (needs a
grants/root design decision), #20 source-file size cap, #1 interp
64-bit WS length truncation, arch-1 fuzz harness.
