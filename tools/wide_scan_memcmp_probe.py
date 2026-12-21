#!/usr/bin/env python3
"""Differential probe for the wide scan / memcmp runtime candidates.

komodo startup work landed wide paths for memcmp (32B stride),
sa_string_starts_with/ends_with (qword + overlapping tail),
sa_string_index_of (SWAR first-byte skip + qword inner compare),
sa_string_index_byte (SWAR) and sa_str_is_ascii (SWAR).  The unit
tests in test/test_sci.ml pin those with one fixed 100B buffer.
This probe sweeps the dimension the unit tests do not: many lengths
around every stride edge (7/8/9, 15/16/17, 31/32/33, 63/64/65,
95/96/97, 127/128/129, 255/256), unaligned bases, and single-byte
mutations at block edges / just outside the compared window, and
checks the native result against a Python oracle for every case.

Buffers are filled with pattern byte(i) = (i*37+11) & 0xff in both
the generated SA and the oracle, so a case is fully described by
(offsets, lengths, one optional mutation).  All cases run in one
native binary; it prints ok only if every check matched.

Usage:
  python3 tools/wide_scan_memcmp_probe.py [--sa-bin PATH]
      [--workdir DIR] [--keep]

Exit 0 = all differential checks passed, 1 = mismatch / build fail.
"""
import argparse
import collections
import os
import subprocess
import sys
import tempfile

BUF = 512
LENGTHS = [0, 1, 2, 3, 6, 7, 8, 9, 15, 16, 17, 31, 32, 33, 39, 40,
           41, 63, 64, 65, 95, 96, 97, 127, 128, 129, 160, 192, 255, 256]
OFFSETS = [0, 1, 3, 7]
EDGE_POS = [0, 1, 7, 8, 15, 16, 31, 32, 33, 63, 64]


def pat(i):
    return (i * 37 + 11) & 0xFF


BASE = bytes(pat(i) for i in range(BUF))


class Probe:
    def __init__(self):
        self.lines = []
        self.counts = collections.Counter()
        self.mut_depth = 0
        self.safe_points = []  # line indices safe to split chunks at
        self.pending_ptr = 0  # offset temps defined but not yet released

    def emit(self, s):
        self.lines.append("    " + s)

    def ptr(self, name, off):
        """Return SA operand for buffer+off, emitting a temp if needed."""
        if off == 0:
            return "&" + name, None
        tmp = "q" + name
        self.pending_ptr += 1
        self.emit(f"{tmp} = add {name}, {off}")
        return "&" + tmp, tmp

    def release(self, tmp):
        if tmp:
            self.emit(f"!{tmp}")
            self.pending_ptr -= 1
            if self.mut_depth == 0 and self.pending_ptr == 0:
                self.safe_points.append(len(self.lines))

    def check(self, family, expr, want):
        self.counts[family] += 1
        self.emit(f"r = {expr}")
        self.emit(f"c = call @chk(r, {want})")
        self.emit("cnt = add cnt, c")
        self.emit("!c")
        self.emit("!r")
        if self.mut_depth == 0 and self.pending_ptr == 0:
            self.safe_points.append(len(self.lines))

    def mutated(self, family, buf, idx, val, fn):
        """Run fn(mutated_copy_of_base) with buf[idx]=val applied in SA."""
        orig = BASE[idx]
        self.mut_depth += 1
        self.emit(f"store {buf}+{idx}, {val} as u8")
        data = bytearray(BASE)
        data[idx] = val
        fn(bytes(data))
        self.emit(f"store {buf}+{idx}, {orig} as u8")
        self.mut_depth -= 1


def oracle_memcmp(a, b, oa, ob, n):
    for k in range(n):
        if a[oa + k] != b[ob + k]:
            return a[oa + k] - b[ob + k]
    return 0


def gen_cases(p):
    # ---- memcmp: lengths x offset pairs, plain + edge mutations ----
    for n in LENGTHS:
        for oa in OFFSETS:
            for ob in OFFSETS:
                if (oa + ob) % 2 and n > 41:
                    continue  # keep the cross product bounded
                pa, ta = p.ptr("a", oa)
                pb, tb = p.ptr("b", ob)
                p.check("memcmp", f"call @memcmp({pa}, {pb}, {n})",
                        oracle_memcmp(BASE, BASE, oa, ob, n))
                p.release(ta)
                p.release(tb)
        # mutations in b at block edges and just outside the window
        for pos in EDGE_POS + ([n - 1, n] if n else [0]):
            if pos > n or pos >= BUF - 8:
                continue
            for val in (0, 255, BASE[pos] ^ 0xFF):
                def fn(bdata, n=n, pos=pos):
                    p.check("memcmp_mut", f"call @memcmp(&a, &b, {n})",
                            oracle_memcmp(BASE, bdata, 0, 0, n))
                p.mutated("memcmp_mut", "b", pos, val, fn)

    # ---- starts_with / ends_with: needle lengths x hay lengths ----
    for n in LENGTHS:
        for hay in {max(n - 1, 0), n, n + 13, 256}:
            if hay > 256:
                continue
            for ob in (0, 3):
                want_s = int(n <= hay and BASE[:n] == BASE[ob:ob + n])
                want_e = int(n <= hay and BASE[hay - n:hay] == BASE[ob:ob + n])
                pb, tb = p.ptr("b", ob)
                p.check("starts_with",
                        f"call @sa_string_starts_with(&a, {hay}, {pb}, {n})",
                        want_s)
                p.check("ends_with",
                        f"call @sa_string_ends_with(&a, {hay}, {pb}, {n})",
                        want_e)
                p.release(tb)
        # needle mutation at edges / just past needle end
        hay = min(n + 13, 256)
        for pos in EDGE_POS + ([n - 1, n] if n else [0]):
            if pos > n:
                continue
            def fn(bdata, n=n, hay=hay):
                want_s = int(BASE[:n] == bdata[:n])
                want_e = int(BASE[hay - n:hay] == bdata[:n])
                p.check("affix_mut",
                        f"call @sa_string_starts_with(&a, {hay}, &b, {n})",
                        want_s)
                p.check("affix_mut",
                        f"call @sa_string_ends_with(&a, {hay}, &b, {n})",
                        want_e)
            p.mutated("affix_mut", "b", pos, BASE[pos] ^ 0x5A, fn)

    # ---- index_of / last_index_of / index_byte ----
    for n in LENGTHS:
        for hay in {n, min(n + 40, 256), 256}:
            if hay < n and n:
                pass
            for ob in (0, 5):
                ndl = BASE[ob:ob + n]
                for frm in {0, 1, 7, 32, max(hay - n, 0), hay}:
                    if frm > hay:
                        continue
                    want = BASE.find(ndl, frm, hay) if n else frm
                    pb, tb = p.ptr("b", ob)
                    p.check("index_of",
                            f"call @sa_string_index_of(&a, {hay}, {pb}, {n}, {frm})",
                            want)
                    p.release(tb)
                # last_index_of(hay, hlen, ndl, nlen, start_cap)
                for cap in {0, 7, 64, 256, 999}:
                    if n == 0:
                        want = min(cap, hay)
                    elif n > hay:
                        want = -1
                    else:
                        hi = min(cap, hay - n)
                        want = BASE.rfind(ndl, 0, hi + n) if hi >= 0 else -1
                        if want > hi:
                            want = -1
                    pb, tb = p.ptr("b", ob)
                    p.check("last_index_of",
                            f"call @sa_string_last_index_of(&a, {hay}, {pb}, {n}, {cap})",
                            want)
                    p.release(tb)
        # needle first/last byte mutated: match must disappear / move
        if n >= 8:
            hay = 256
            for pos in (0, 7, 8, n - 1):
                def fn(bdata, n=n, hay=hay):
                    want = BASE.find(bdata[:n], 0, hay)
                    p.check("index_of_mut",
                            f"call @sa_string_index_of(&a, {hay}, &b, {n}, 0)",
                            want)
                p.mutated("index_of_mut", "b", pos, BASE[pos] ^ 0xFF, fn)
    for hay in (0, 7, 8, 9, 64, 100, 256):
        for k in (0, 1, 7, 8, 31, 63, 90, 200, 255):
            byte = pat(k)
            for frm in {0, 1, 8, 32, hay}:
                if frm > hay:
                    continue
                idx = BASE.find(bytes([byte]), frm, hay)
                want = idx - frm if idx >= 0 else -1
                p.check("index_byte",
                        f"call @sa_string_index_byte(&a, {hay}, {frm}, {byte})",
                        want)
    p.check("index_byte", "call @sa_string_index_byte(&a, 64, 65, 65)", -1)

    # ---- is_ascii: pattern has high bytes; sweep + edge mutations ----
    for n in LENGTHS:
        for oa in OFFSETS:
            pa, ta = p.ptr("a", oa)
            want = int(all(x < 128 for x in BASE[oa:oa + n]))
            p.check("is_ascii", f"call @sa_str_is_ascii({pa}, {n})", want)
            p.release(ta)
    # ascii-clean window: overwrite a[0:64] with 'A', probe edges
    for i in range(64):
        p.emit(f"store a+{i}, 65 as u8")
    clean = bytearray(BASE)
    for i in range(64):
        clean[i] = 65
    for n in (0, 7, 8, 9, 16, 31, 32, 33, 63, 64, 65):
        want = int(all(x < 128 for x in clean[:n]))
        p.check("is_ascii_clean", f"call @sa_str_is_ascii(&a, {n})", want)
    for pos in (0, 7, 8, 31, 63):
        for val in (127, 128, 255):
            def fn(adata, pos=pos):
                want = int(all(x < 128 for x in adata[:64]))
                p.check("is_ascii_mut", "call @sa_str_is_ascii(&a, 64)", want)
                want8 = int(all(x < 128 for x in adata[:8]))
                p.check("is_ascii_mut", "call @sa_str_is_ascii(&a, 8)", want8)
            # a[pos] currently 65, restore to 65 not BASE[pos]
            p.mut_depth += 1
            p.emit(f"store a+{pos}, {val} as u8")
            data = bytearray(clean)
            data[pos] = val
            fn(bytes(data))
            p.emit(f"store a+{pos}, 65 as u8")
            p.mut_depth -= 1
    for i in range(64):
        p.emit(f"store a+{i}, {BASE[i]} as u8")


def gen_sa(p):
    total = sum(p.counts.values())
    # split checks into chunk fns under the fn-size guard (5000 insts);
    # split only at safe points so a mutation store/restore pair and
    # its check never straddle two chunks
    chunks, start = [], 0
    for sp in p.safe_points:
        if sp - start >= 1200:
            chunks.append(p.lines[start:sp])
            start = sp
    chunks.append(p.lines[start:])
    chunk_src = ""
    calls = ""
    for k, lines in enumerate(chunks):
        chunk_src += (f"@chunk{k}(&a: ptr, &b: ptr, cnt: i64) -> i64:\n"
                      "L_ENTRY:\n" + "\n".join(lines) + "\n    return cnt\n")
        calls += f"    cnt = call @chunk{k}(&a, &b, cnt)\n"
    body = calls.rstrip("\n")
    return f"""@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@const OK_MSG = utf8:"ok\\n"
@const ERR_MSG = utf8:"err\\n"
@extern memcmp(&a: ptr, &b: ptr, len: u64) -> i32
@extern sa_string_starts_with(&hay: ptr, hay_len: u64, &ndl: ptr, ndl_len: u64) -> i64
@extern sa_string_ends_with(&hay: ptr, hay_len: u64, &ndl: ptr, ndl_len: u64) -> i64
@extern sa_string_index_of(&hay: ptr, hay_len: u64, &ndl: ptr, ndl_len: u64, from: u64) -> i64
@extern sa_string_last_index_of(&hay: ptr, hay_len: u64, &ndl: ptr, ndl_len: u64, cap: u64) -> i64
@extern sa_string_index_byte(&hay: ptr, hlen: u64, from: u64, byte: u64) -> i64
@extern sa_str_is_ascii(&p: ptr, len: u64) -> i64
@chk(v: i64, want: i64) -> i64:
L_ENTRY:
    ok = eq v, want
    !v
    !want
    br ok -> L_Y, L_N
L_Y:
    !ok
    return 1
L_N:
    !ok
    return 0
{chunk_src}@ffi_wrapper main() -> i32:
L_ENTRY:
    a = alloc {BUF}
    b = alloc {BUF}
    cnt = 0 as i64
    i = 0 as i64
    jmp L_FILL
L_FILL:
    t = mul i, 37
    t2 = add t, 11
    !t
    pa = add a, i
    store pa+0, t2 as u8
    !pa
    pb = add b, i
    store pb+0, t2 as u8
    !pb
    !t2
    i = add i, 1
    lt = slt i, {BUF}
    br lt -> L_FILL, L_T1
L_T1:
    !lt
    !i
{body}
    !a
    !b
    ok = eq cnt, {total}
    !cnt
    br ok -> L_Y, L_N
L_Y:
    !ok
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_N:
    !ok
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
""", total



BENCH_N = 11 * 1024 * 1024  # scan_spans input size in komodo 76967


def bench_sa(kind, reps):
    """11MB buffer filled with 'a'; one wide op repeated reps times.
    kind=fill is the baseline (fill only) subtracted by the caller."""
    if kind == "fill":
        body = ""
    elif kind == "index_byte_absent":
        body = f"""    r = call @sa_string_index_byte(&a, {BENCH_N}, 0, 34)
    acc = add acc, r
    !r
"""
    elif kind == "memcmp_eq":
        body = f"""    r = call @memcmp(&a, &b, {BENCH_N})
    acc = add acc, r
    !r
"""
    elif kind == "is_ascii":
        body = f"""    r = call @sa_str_is_ascii(&a, {BENCH_N})
    acc = add acc, r
    !r
"""
    elif kind == "index_of_absent40":
        body = f"""    r = call @sa_string_index_of(&a, {BENCH_N}, &b, 40, 0)
    acc = add acc, r
    !r
"""
    elif kind == "alloc64":
        body = """    q = alloc 64
    store q+0, 65 as u8
    !q
"""
    else:
        raise ValueError(kind)
    return f"""@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@const OK_MSG = utf8:"ok\\n"
@extern memcmp(&a: ptr, &b: ptr, len: u64) -> i32
@extern memset(&p: ptr, v: i64, len: u64) -> ptr
@extern sa_string_index_of(&hay: ptr, hay_len: u64, &ndl: ptr, ndl_len: u64, from: u64) -> i64
@extern sa_string_index_byte(&hay: ptr, hlen: u64, from: u64, byte: u64) -> i64
@extern sa_str_is_ascii(&p: ptr, len: u64) -> i64
@ffi_wrapper main() -> i32:
L_ENTRY:
    a = alloc {BENCH_N}
    b = alloc {BENCH_N}
    fa = call @memset(&a, 97, {BENCH_N})
    !fa
    fb = call @memset(&b, 97, {BENCH_N})
    !fb
    acc = 0 as i64
    store b+0, {98 if kind == "index_of_absent40" else 97} as u8
    j = 0 as i64
    jmp L_LOOP
L_LOOP:
{body}    j = add j, 1
    lt2 = slt j, {reps}
    br lt2 -> L_LOOP, L_DONE
L_DONE:
    !lt2
    !j
    !acc
    !a
    !b
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
"""


def run_bench(sa_bin, workdir):
    """Price the wide ops against scan_spans 0.405s / 11MB (~27MB/s,
    komodo 76967) and give alloc/compare unit prices for the
    generic-compare share of typed decode.  Median of 3, fill-only
    baseline subtracted.  Pricing only, not a startup claim."""
    import statistics
    import time
    kinds = [("fill", 1), ("index_byte_absent", 200), ("memcmp_eq", 200),
             ("is_ascii", 200), ("index_of_absent40", 200),
             ("alloc64", 20000000)]
    times = {}
    for kind, reps in kinds:
        sa = os.path.join(workdir, f"bench_{kind}.sa")
        asm = os.path.join(workdir, f"bench_{kind}.s")
        obj = os.path.join(workdir, f"bench_{kind}.o")
        exe = os.path.join(workdir, f"bench_{kind}")
        with open(sa, "w") as f:
            f.write(bench_sa(kind, reps))
        for cmd in ([sa_bin, "build-asm", sa, "-o", asm],
                    ["as", "-o", obj, asm], ["ld", "-o", exe, obj]):
            r = run(cmd)
            if r.returncode != 0:
                print(r.stdout[-1000:], r.stderr[-1000:])
                print(f"FAIL bench build {kind}")
                return 1
        ts = []
        for _ in range(3):
            t0 = time.perf_counter()
            r = subprocess.run([exe], capture_output=True, text=True,
                               timeout=120)
            ts.append(time.perf_counter() - t0)
            if r.returncode != 0 or r.stdout != "ok\n":
                print(f"FAIL bench run {kind} rc={r.returncode} {r.stdout!r}")
                return 1
        times[kind] = (statistics.median(ts), reps)
        print(f"bench {kind}: median {times[kind][0]:.3f}s reps={reps}")
    base = times["fill"][0]
    print(f"bench baseline fill-only: {base:.3f}s (subtracted)")
    for kind, reps in kinds[1:]:
        net = max(times[kind][0] - base, 1e-9)
        if kind == "alloc64":
            print(f"price alloc64: {net / reps * 1e9:.1f} ns/op "
                  f"({reps} ops net {net:.3f}s)")
        else:
            mb = BENCH_N * reps / 1048576
            print(f"price {kind}: {mb / net:.0f} MiB/s "
                  f"({mb:.0f} MiB net {net:.3f}s; scan_spans ref ~27MB/s)")
    return 0


def run(cmd, **kw):
    print("+", " ".join(cmd), flush=True)
    return subprocess.run(cmd, capture_output=True, text=True, **kw)


def main():
    ap = argparse.ArgumentParser()
    repo = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
    ap.add_argument("--sa-bin", default=os.path.join(
        repo, "_build/default/bin/main.exe"))
    ap.add_argument("--workdir", default=None)
    ap.add_argument("--keep", action="store_true")
    ap.add_argument("--bench", action="store_true",
                    help="also price wide ops on 11MB vs scan_spans ref")
    args = ap.parse_args()

    p = Probe()
    gen_cases(p)
    src, total = gen_sa(p)
    for fam in sorted(p.counts):
        print(f"cases {fam}: {p.counts[fam]}")
    print(f"cases total: {total}")

    workdir = args.workdir or tempfile.mkdtemp(prefix="wide-probe-")
    os.makedirs(workdir, exist_ok=True)
    sa = os.path.join(workdir, "probe.sa")
    asm = os.path.join(workdir, "probe.s")
    obj = os.path.join(workdir, "probe.o")
    exe = os.path.join(workdir, "probe")
    with open(sa, "w") as f:
        f.write(src)
    print(f"probe.sa bytes: {len(src)} workdir: {workdir}")

    if not os.path.exists(args.sa_bin):
        print(f"FAIL: sa binary not found: {args.sa_bin} "
              f"(build first: dune build bin/main.exe)")
        return 1
    r = run([args.sa_bin, "build-asm", sa, "-o", asm])
    if r.returncode != 0:
        print(r.stdout[-2000:], r.stderr[-2000:])
        print("FAIL: build-asm")
        return 1
    # the wide loops must actually be the code under test
    with open(asm) as f:
        asm_text = f.read()
    for label in (".Lmemcmp_32:", ".Lsw_wide:", ".Lew_wide:",
                  ".Lio_wide:", ".Lsascii_wide:"):
        if label not in asm_text:
            print(f"FAIL: wide loop {label} not emitted")
            return 1
    print("wide loops emitted: memcmp_32 sw_wide ew_wide io_wide sascii_wide")
    r = run(["as", "-o", obj, asm])
    if r.returncode == 0:
        r = run(["ld", "-o", exe, obj])
    if r.returncode != 0:
        print(r.stdout[-2000:], r.stderr[-2000:])
        print("FAIL: as/ld")
        return 1
    r = run([exe], timeout=60)
    print(f"native rc={r.returncode} out={r.stdout.strip()!r}")
    if r.returncode == 0 and r.stdout == "ok\n":
        print(f"PASS wide-scan/memcmp differential: {total}/{total}")
        if args.bench:
            return run_bench(args.sa_bin, workdir)
        return 0
    print(f"FAIL wide-scan/memcmp differential (see {workdir})")
    return 1


if __name__ == "__main__":
    sys.exit(main())
