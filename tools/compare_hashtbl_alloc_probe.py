#!/usr/bin/env python3
"""Differential + unit-price probe for compare / Hashtbl / alloc.

komodo 77049 (typed decode/scan close-out): the source-shape batch
took only 0.21s off; parse 1.42s + decode 1.05s remain, mostly unit
price -- "compare/equal/Hashtbl unit price and alloc/GC are the SA
share".  This probe prices that share on the bear backend, using the
exact SA shapes the ocaml-sa frontend emits today (read from
ocaml-sa bin/main.ml, replicated here under probe_* names):

  String.equal / String.compare
      -> ocaml_str_compare: two ocaml_str_len calls (header + pad
         byte), one memcmp over min length, sign normalize.
         No pointer-equality shortcut, no length-inequality
         shortcut: equal pays the full compare shape.
  Hashtbl.hash on a string (caml_hash)
      -> ocaml_hash_string: byte-at-a-time pack into 4-byte words
         (inner loop per byte), one ocaml_hash_mix call per word,
         length xored in, then ocaml_hash_final, masked 30 bits.
  Hashtbl.find
      -> hash, land (size-1), bucket walk, String.equal per node.
  alloc
      -> SA alloc/free by size class, zeroing vs alloc_nozero, and
         the 32B Cons-node shape (alloc + 3 field stores).

Differential half: every shape runs natively against a Python
oracle (caml_hash oracle verified against stock OCaml Hashtbl.hash
on directed values).  Bench half (--bench): ns/op, median of 3,
empty-loop baseline subtracted, plus derived slopes (hash per byte,
per extra bucket-chain compare, equal-over-memcmp overhead) and an
ops-to-burn-1.0s conversion so komodo's parse/decode seconds can be
divided by a price instead of guessed.  Pricing only: no startup
claim without komodo's listening A/B.

Usage:
  python3 tools/compare_hashtbl_alloc_probe.py [--sa-bin PATH]
      [--workdir DIR] [--bench]

Exit 0 = all differential checks passed, 1 = mismatch / build fail.
"""
import argparse
import collections
import os
import statistics
import subprocess
import sys
import tempfile
import time

MASK32 = 0xFFFFFFFF
LENGTHS = [0, 1, 2, 3, 4, 5, 7, 8, 9, 12, 15, 16, 17, 24, 31, 32,
           33, 40, 48, 63, 64, 65, 96, 128]


def pat(n, seed):
    return bytes(((i * 37 + 11 + seed) & 0xFF) for i in range(n))


def hash_mix(h, w):
    w = (w * 3432918353) & MASK32
    w = ((w << 15) | (w >> 17)) & MASK32
    w = (w * 461845907) & MASK32
    h ^= w
    h = ((h << 13) | (h >> 19)) & MASK32
    return (h * 5 + 3864292196) & MASK32


def hash_final(h):
    h ^= h >> 16
    h = (h * 2246822507) & MASK32
    h ^= h >> 13
    h = (h * 3266489909) & MASK32
    h ^= h >> 16
    return h


def hash_str(data):
    """caml_hash seed 0 on a string, as ocaml_hash emits it."""
    h = 0
    n = len(data)
    i = 0
    while i + 4 <= n:
        h = hash_mix(h, int.from_bytes(data[i:i + 4], "little"))
        i += 4
    if i < n:
        h = hash_mix(h, int.from_bytes(data[i:], "little"))
    h ^= n
    return hash_final(h) & 0x3FFFFFFF


def oracle_compare(a, b):
    return (a > b) - (a < b)


RUNTIME_SA = r"""
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@const OK_MSG = utf8:"ok\n"
@const ERR_MSG = utf8:"err\n"
@extern memcmp(&a: ptr, &b: ptr, len: u64) -> i32
@probe_str_len(s: i64) -> i64:
L_ENTRY:
    hdr = load s-8 as i64
    w = lshr hdr, 10
    nb = mul w, 8
    last = sub nb, 1
    p = add s, last
    pad = load p+0 as u8
    t = sub nb, pad
    r = sub t, 1
    return r
@probe_str_compare(a: i64, b: i64) -> i64:
L_ENTRY:
    la = call @probe_str_len(a)
    lb = call @probe_str_len(b)
    smaller = slt la, lb
    br smaller -> L_NA, L_NB
L_NA:
    n = add la, 0
    jmp L_0
L_NB:
    n = add lb, 0
L_0:
    c = call @memcmp(&a, &b, n)
    nz = ne c, 0
    br nz -> L_C, L_TAIL
L_C:
    lt = slt c, 0
    br lt -> L_LT, L_GT
L_TAIL:
    lt2 = slt la, lb
    br lt2 -> L_LT, L_GE
L_GE:
    gt = sgt la, lb
    br gt -> L_GT, L_EQ
L_LT:
    return -1
L_GT:
    return 1
L_EQ:
    return 0
@probe_hash_mix(h: i64, w0: i64) -> i64:
L_ENTRY:
    w = mul w0, 3432918353
    w = and w, 4294967295
    a = shl w, 15
    b = lshr w, 17
    w = or a, b
    w = and w, 4294967295
    w = mul w, 461845907
    w = and w, 4294967295
    h = xor h, w
    a = shl h, 13
    b = lshr h, 19
    h = or a, b
    h = and h, 4294967295
    h = mul h, 5
    h = add h, 3864292196
    h = and h, 4294967295
    return h
@probe_hash_final(h: i64) -> i64:
L_ENTRY:
    a = lshr h, 16
    h = xor h, a
    h = mul h, 2246822507
    h = and h, 4294967295
    a = lshr h, 13
    h = xor h, a
    h = mul h, 3266489909
    h = and h, 4294967295
    a = lshr h, 16
    h = xor h, a
    return h
@probe_hash_string(h: i64, s: i64) -> i64:
L_ENTRY:
    n = call @probe_str_len(s)
    i = 0
L_C:
    j = add i, 4
    more = sle j, n
    br more -> L_B, L_TAIL
L_B:
    w = 0
    k = 0
L_W:
    wmore = slt k, 4
    br wmore -> L_WB, L_WE
L_WB:
    t = add i, k
    p = add s, t
    c = load p+0 as u8
    sh = mul k, 8
    c = shl c, sh
    w = or w, c
    k = add k, 1
    jmp L_W
L_WE:
    h = call @probe_hash_mix(h, w)
    i = add i, 4
    jmp L_C
L_TAIL:
    left = sub n, i
    none = eq left, 0
    br none -> L_LEN, L_TB
L_TB:
    w = 0
    k = 0
L_TW:
    wmore = slt k, left
    br wmore -> L_TWB, L_TWE
L_TWB:
    t = add i, k
    p = add s, t
    c = load p+0 as u8
    sh = mul k, 8
    c = shl c, sh
    w = or w, c
    k = add k, 1
    jmp L_TW
L_TWE:
    h = call @probe_hash_mix(h, w)
L_LEN:
    nn = and n, 4294967295
    h = xor h, nn
    return h
@probe_hash_str(s: i64) -> i64:
L_ENTRY:
    h = call @probe_hash_string(0, s)
    h = call @probe_hash_final(h)
    r = and h, 1073741823
    return r
@probe_arena_alloc(st: i64, total: i64) -> i64:
L_ENTRY:
    base = load st+0 as i64
    nxt = add base, total
    store st+0, nxt as i64
    return base
@probe_mkstr(st: i64, n: i64, seed: i64) -> i64:
L_ENTRY:
    t = add n, 8
    w = lshr t, 3
    nb = mul w, 8
    total = add nb, 8
    base = call @probe_arena_alloc(st, total)
    s = add base, 8
    hdr = shl w, 10
    hdr = or hdr, 252
    store base+0, hdr as i64
    i = 0 as i64
    jmp L_C
L_C:
    more = slt i, n
    br more -> L_B, L_PAD
L_B:
    v = mul i, 37
    v = add v, 11
    v = add v, seed
    p = add s, i
    store p+0, v as u8
    i = add i, 1
    jmp L_C
L_PAD:
    last = sub nb, 1
    p2 = add s, last
    a = sub nb, n
    pad = sub a, 1
    store p2+0, pad as u8
    return s
@probe_ht_create(st: i64, size: i64) -> i64:
L_ENTRY:
    total = mul size, 8
    tbl = call @probe_arena_alloc(st, total)
    return tbl
@probe_ht_add_bucket(st: i64, tbl: i64, idx: i64, key: i64, data: i64) -> i64:
L_ENTRY:
    node = call @probe_arena_alloc(st, 32)
    store node+0, key as i64
    store node+8, data as i64
    off = mul idx, 8
    slot = add tbl, off
    old = load slot+0 as i64
    store node+16, old as i64
    store slot+0, node as i64
    return 0
@probe_ht_add(st: i64, tbl: i64, mask: i64, key: i64, data: i64) -> i64:
L_ENTRY:
    h = call @probe_hash_str(key)
    idx = and h, mask
    r = call @probe_ht_add_bucket(st, tbl, idx, key, data)
    return r
@probe_ht_find(tbl: i64, mask: i64, key: i64) -> i64:
L_ENTRY:
    h = call @probe_hash_str(key)
    idx = and h, mask
    off = mul idx, 8
    slot = add tbl, off
    node = load slot+0 as i64
    jmp L_C
L_C:
    none = eq node, 0
    br none -> L_MISS, L_B
L_B:
    k = load node+0 as i64
    c = call @probe_str_compare(key, k)
    eq0 = eq c, 0
    br eq0 -> L_HIT, L_NEXT
L_HIT:
    d = load node+8 as i64
    return d
L_NEXT:
    node = load node+16 as i64
    jmp L_C
L_MISS:
    return -1
@probe_leaf(x: i64) -> i64:
L_ENTRY:
    r = add x, 1
    return r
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
"""


class Gen:
    """Accumulates check lines, splitting into chunk fns at safe
    points (no live temp across a split; arena state is passed in)."""

    def __init__(self):
        self.lines = []
        self.counts = collections.Counter()
        self.safe = []
        self.seq = 0
        self.no_split = False

    def emit(self, s):
        self.lines.append("    " + s)

    def fresh(self, prefix):
        self.seq += 1
        return f"{prefix}{self.seq}"

    def check(self, family, expr, want):
        self.counts[family] += 1
        r = self.fresh("r")
        c = self.fresh("c")
        self.emit(f"{r} = {expr}")
        self.emit(f"{c} = call @chk({r}, {want})")
        self.emit(f"cnt = add cnt, {c}")
        if not self.no_split:
            self.safe.append(len(self.lines))

    def mkstr(self, n, seed):
        v = self.fresh("s")
        self.emit(f"{v} = call @probe_mkstr(st, {n}, {seed})")
        return v


def gen_cases(g):
    # ---- str_compare / equal: length pairs x seed relations ----
    for la in LENGTHS:
        for lb in {la, la + 1, max(la - 1, 0)}:
            for sa, sb in ((0, 0), (0, 1), (7, 0)):
                a = g.mkstr(la, sa)
                b = g.mkstr(lb, sb)
                want = oracle_compare(pat(la, sa), pat(lb, sb))
                g.check("compare",
                        f"call @probe_str_compare({a}, {b})", want)
                g.check("equal",
                        f"call @probe_str_compare({a}, {b})",
                        0 if want == 0 else want)
    # mutation at block edges / last byte / just past compare window
    for n in (1, 4, 8, 9, 16, 17, 32, 33, 64):
        for pos in {0, 1, 3, 4, 7, 8, 15, 16, 31, n - 1}:
            if pos >= n:
                continue
            for val in (0, 255):
                a = g.mkstr(n, 0)
                b = g.mkstr(n, 0)
                g.emit(f"store {b}+{pos}, {val} as u8")
                bb = bytearray(pat(n, 0))
                bb[pos] = val
                want = oracle_compare(pat(n, 0), bytes(bb))
                g.check("compare_mut",
                        f"call @probe_str_compare({a}, {b})", want)
    # str_len over the same sweep
    for n in LENGTHS:
        a = g.mkstr(n, 3)
        g.check("str_len", f"call @probe_str_len({a})", n)

    # ---- hash: mix/final directed + hash_str sweep ----
    for h, w in ((0, 0), (0, 1), (12345, 0xDEADBEEF & MASK32),
                 (MASK32, MASK32), (7, 0x01020304)):
        g.check("hash_mix", f"call @probe_hash_mix({h}, {w})",
                hash_mix(h, w))
        g.check("hash_final", f"call @probe_hash_final({h})",
                hash_final(h))
    for n in list(range(0, 70)) + [96, 128, 255, 256]:
        for seed in (0, 1, 7):
            a = g.mkstr(n, seed)
            g.check("hash_str", f"call @probe_hash_str({a})",
                    hash_str(pat(n, seed)))

    # ---- hashtbl: insert 120 keys, find fresh copies, miss, shadow
    g.no_split = True  # tbl/keys live across the whole section
    tbl = g.fresh("tbl")
    g.emit(f"{tbl} = call @probe_ht_create(st, 64)")
    keys = []
    expect = {}
    for i in range(120):
        n = 4 + (i % 17)
        seed = i * 3 + 1
        k = g.mkstr(n, seed)
        g.emit(f"{g.fresh('z')} = call @probe_ht_add(st, {tbl}, 63, {k}, {i})")
        keys.append((n, seed))
        expect[pat(n, seed)] = i  # add shadows: last wins
    for n, seed in keys:
        k = g.mkstr(n, seed)  # fresh pointer, equal content
        g.check("ht_find", f"call @probe_ht_find({tbl}, 63, {k})",
                expect[pat(n, seed)])
    for i in range(40):
        n = 5 + (i % 13)
        seed = 10000 + i * 7
        if pat(n, seed) in expect:
            continue
        k = g.mkstr(n, seed)
        g.check("ht_miss", f"call @probe_ht_find({tbl}, 63, {k})", -1)
    # shadow: re-add first key with new data, find must see new data
    n, seed = keys[0]
    k = g.mkstr(n, seed)
    g.emit(f"{g.fresh('z')} = call @probe_ht_add(st, {tbl}, 63, {k}, 9999)")
    k2 = g.mkstr(n, seed)
    g.check("ht_shadow", f"call @probe_ht_find({tbl}, 63, {k2})", 9999)

    # ---- alloc: write first/last byte, read back, free ----
    for sz in (8, 16, 24, 32, 48, 64, 96, 128, 256, 1024):
        q = g.fresh("q")
        g.emit(f"{q} = alloc {sz}")
        g.emit(f"store {q}+0, 65 as u8")
        g.emit(f"store {q}+{sz - 1}, 66 as u8")
        g.check("alloc", f"load {q}+0 as u8", 65)
        g.check("alloc", f"load {q}+{sz - 1} as u8", 66)
        g.emit(f"!{q}")
        g.safe.append(len(g.lines))
    q = g.fresh("q")
    g.emit(f"{q} = alloc_nozero 64")
    g.emit(f"store {q}+63, 67 as u8")
    g.check("alloc_nozero", f"load {q}+63 as u8", 67)
    g.emit(f"!{q}")
    g.no_split = False
    g.safe.append(len(g.lines))


def gen_sa(g):
    total = sum(g.counts.values())
    chunks, start = [], 0
    for sp in g.safe:
        if sp - start >= 1000:
            chunks.append(g.lines[start:sp])
            start = sp
    chunks.append(g.lines[start:])
    chunk_src = ""
    calls = ""
    for k, lines in enumerate(chunks):
        chunk_src += (f"@chunk{k}(st: i64, cnt: i64) -> i64:\n"
                      "L_ENTRY:\n" + "\n".join(lines) + "\n"
                      "    return cnt\n")
        calls += f"    cnt = call @chunk{k}(st, cnt)\n"
    return RUNTIME_SA + chunk_src + f"""@ffi_wrapper main() -> i32:
L_ENTRY:
    arena = alloc 4194304
    st = alloc 16
    store st+0, arena as i64
    cnt = 0 as i64
{calls}    ok = eq cnt, {total}
    !st
    !arena
    br ok -> L_Y, L_N
L_Y:
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
L_N:
    call @sa_print_bytes(&ERR_MSG, 4)
    return 1
""", total


# ---------------- bench ----------------

def bench_setup(kind):
    """SA lines before the loop; defines a8/b8/a16/b16/a32/b32/a17,
    tbl (hit1), tbl4 (target 4th in its bucket), tblm (miss chain),
    key16/miss16 as needed.  Bucket indices from the Python oracle."""
    lines = [
        "    arena = alloc 4194304",
        "    st = alloc 16",
        "    store st+0, arena as i64",
        "    a8 = call @probe_mkstr(st, 8, 0)",
        "    b8 = call @probe_mkstr(st, 8, 0)",
        "    a16 = call @probe_mkstr(st, 16, 0)",
        "    b16 = call @probe_mkstr(st, 16, 0)",
        "    d16 = call @probe_mkstr(st, 16, 1)",
        "    a17 = call @probe_mkstr(st, 17, 0)",
        "    a32 = call @probe_mkstr(st, 32, 0)",
        "    b32 = call @probe_mkstr(st, 32, 0)",
    ]
    if kind.startswith("ht_"):
        key = pat(16, 0)
        idx = hash_str(key) & 63
        lines.append("    tbl = call @probe_ht_create(st, 64)")
        lines.append(
            f"    z = call @probe_ht_add(st, tbl, 63, a16, 42)")
        lines.append("    tbl4 = call @probe_ht_create(st, 64)")
        lines.append(
            f"    z = call @probe_ht_add_bucket(st, tbl4, {idx}, a16, 42)")
        for s in (11, 22, 33):  # dummies prepended: target ends 4th
            lines.append(
                f"    dk = call @probe_mkstr(st, 16, {s})")
            lines.append(
                f"    z = call @probe_ht_add_bucket(st, tbl4, {idx}, dk, 1)")
        miss = pat(16, 999)
        midx = hash_str(miss) & 63
        lines.append("    m16 = call @probe_mkstr(st, 16, 999)")
        lines.append("    tblm = call @probe_ht_create(st, 64)")
        for s in (44, 55, 66, 77):
            lines.append(
                f"    dk = call @probe_mkstr(st, 16, {s})")
            lines.append(
                f"    z = call @probe_ht_add_bucket(st, tblm, {midx}, dk, 1)")
    return "\n".join(lines) + "\n"


BENCH_BODY = {
    "loop_empty": "",
    "call_leaf": "    r = call @probe_leaf(acc)\n    acc = add acc, r\n",
    "str_len16": "    r = call @probe_str_len(a16)\n    acc = add acc, r\n",
    "memcmp_eq8": "    r = call @memcmp(&a8, &b8, 8)\n    acc = add acc, r\n",
    "memcmp_eq16": "    r = call @memcmp(&a16, &b16, 16)\n    acc = add acc, r\n",
    "memcmp_eq32": "    r = call @memcmp(&a32, &b32, 32)\n    acc = add acc, r\n",
    "memcmp_diff0_16": "    r = call @memcmp(&a16, &d16, 16)\n    acc = add acc, r\n",
    "str_compare_eq8": "    r = call @probe_str_compare(a8, b8)\n    acc = add acc, r\n",
    "str_compare_eq16": "    r = call @probe_str_compare(a16, b16)\n    acc = add acc, r\n",
    "str_compare_eq32": "    r = call @probe_str_compare(a32, b32)\n    acc = add acc, r\n",
    "str_compare_diff0_16": "    r = call @probe_str_compare(a16, d16)\n    acc = add acc, r\n",
    "str_compare_prefix16_17": "    r = call @probe_str_compare(a16, a17)\n    acc = add acc, r\n",
    "hash_mix": "    r = call @probe_hash_mix(acc, 305419896)\n    acc = add acc, r\n",
    "hash_str8": "    r = call @probe_hash_str(a8)\n    acc = add acc, r\n",
    "hash_str16": "    r = call @probe_hash_str(a16)\n    acc = add acc, r\n",
    "hash_str32": "    r = call @probe_hash_str(a32)\n    acc = add acc, r\n",
    "ht_find_hit1_16": "    r = call @probe_ht_find(tbl, 63, b16)\n    acc = add acc, r\n",
    "ht_find_hit4_16": "    r = call @probe_ht_find(tbl4, 63, b16)\n    acc = add acc, r\n",
    "ht_find_miss4_16": "    r = call @probe_ht_find(tblm, 63, m16)\n    acc = add acc, r\n",
    "alloc16": "    q = alloc 16\n    store q+0, 65 as u8\n    !q\n",
    "alloc32": "    q = alloc 32\n    store q+0, 65 as u8\n    !q\n",
    "alloc64": "    q = alloc 64\n    store q+0, 65 as u8\n    !q\n",
    "alloc128": "    q = alloc 128\n    store q+0, 65 as u8\n    !q\n",
    "alloc64_nozero": "    q = alloc_nozero 64\n    store q+0, 65 as u8\n    !q\n",
    "alloc32_cons": ("    q = alloc 32\n    store q+0, a16 as i64\n"
                     "    store q+8, 42 as i64\n    store q+16, 0 as i64\n"
                     "    !q\n"),
}

BENCH_REPS = {
    "loop_empty": 20000000, "call_leaf": 20000000, "str_len16": 20000000,
    "hash_str8": 5000000, "hash_str16": 5000000, "hash_str32": 5000000,
    "ht_find_hit1_16": 5000000, "ht_find_hit4_16": 5000000,
    "ht_find_miss4_16": 5000000,
}
DEFAULT_REPS = 20000000


def bench_sa(kind, reps):
    return RUNTIME_SA + f"""@ffi_wrapper main() -> i32:
L_ENTRY:
{bench_setup(kind)}    acc = 0 as i64
    j = 0 as i64
    jmp L_LOOP
L_LOOP:
{BENCH_BODY[kind]}    j = add j, 1
    lt2 = slt j, {reps}
    br lt2 -> L_LOOP, L_DONE
L_DONE:
    !st
    !arena
    call @sa_print_bytes(&OK_MSG, 3)
    return 0
"""


def run(cmd, **kw):
    print("+", " ".join(cmd), flush=True)
    return subprocess.run(cmd, capture_output=True, text=True, **kw)


def build_native(sa_bin, workdir, name, src):
    sa = os.path.join(workdir, name + ".sa")
    asm = os.path.join(workdir, name + ".s")
    obj = os.path.join(workdir, name + ".o")
    exe = os.path.join(workdir, name)
    with open(sa, "w") as f:
        f.write(src)
    for cmd in ([sa_bin, "build-asm", sa, "-o", asm],
                ["as", "-o", obj, asm], ["ld", "-o", exe, obj]):
        r = run(cmd)
        if r.returncode != 0:
            print(r.stdout[-2000:], r.stderr[-2000:])
            return None
    return exe


def run_bench(sa_bin, workdir):
    """ns/op per shape, median of 3, loop baseline subtracted."""
    prices = {}
    for kind in BENCH_BODY:
        reps = BENCH_REPS.get(kind, DEFAULT_REPS)
        exe = build_native(sa_bin, workdir, "bench_" + kind,
                           bench_sa(kind, reps))
        if exe is None:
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
        prices[kind] = (statistics.median(ts), reps)
        print(f"bench {kind}: median {prices[kind][0]:.3f}s reps={reps}")
    base = prices["loop_empty"][0] / prices["loop_empty"][1]
    print(f"bench baseline loop_empty: {base * 1e9:.2f} ns/op (subtracted)")
    ns = {}
    for kind, (t, reps) in prices.items():
        if kind == "loop_empty":
            continue
        ns[kind] = max(t / reps - base, 0.0) * 1e9
        print(f"price {kind}: {ns[kind]:.1f} ns/op "
              f"({1e9 / ns[kind] / 1e6:.1f}M ops burn 1.0s)"
              if ns[kind] > 0 else f"price {kind}: ~0 ns/op")
    def slope(a, b, per):
        return (ns[a] - ns[b]) / per
    print(f"derived equal-over-memcmp16: "
          f"{ns['str_compare_eq16'] - ns['memcmp_eq16']:.1f} ns "
          f"(2x str_len calls + sign normalize)")
    print(f"derived hash per byte (8->32): "
          f"{slope('hash_str32', 'hash_str8', 24):.2f} ns/B")
    print(f"derived per extra chain compare (hit4-hit1)/3: "
          f"{slope('ht_find_hit4_16', 'ht_find_hit1_16', 3):.1f} ns")
    print(f"derived alloc zeroing 64 (zero-nozero): "
          f"{ns['alloc64'] - ns['alloc64_nozero']:.1f} ns")
    print("context komodo 77049: parse 1.42s + decode 1.05s remain; "
          "divide by a price above for the op count that would "
          "explain it (pricing only, no startup claim)")
    return 0


def main():
    ap = argparse.ArgumentParser()
    repo = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
    ap.add_argument("--sa-bin", default=os.path.join(
        repo, "_build/default/bin/main.exe"))
    ap.add_argument("--workdir", default=None)
    ap.add_argument("--bench", action="store_true",
                    help="also price compare/Hashtbl/alloc shapes")
    args = ap.parse_args()

    g = Gen()
    gen_cases(g)
    src, total = gen_sa(g)
    for fam in sorted(g.counts):
        print(f"cases {fam}: {g.counts[fam]}")
    print(f"cases total: {total}")

    workdir = args.workdir or tempfile.mkdtemp(prefix="cmp-probe-")
    os.makedirs(workdir, exist_ok=True)
    print(f"probe.sa bytes: {len(src)} workdir: {workdir}")
    if not os.path.exists(args.sa_bin):
        print(f"FAIL: sa binary not found: {args.sa_bin} "
              f"(build first: dune build bin/main.exe)")
        return 1
    exe = build_native(args.sa_bin, workdir, "probe", src)
    if exe is None:
        print("FAIL: build-asm/as/ld")
        return 1
    r = run([exe], timeout=60)
    print(f"native rc={r.returncode} out={r.stdout.strip()!r}")
    if r.returncode == 0 and r.stdout == "ok\n":
        print(f"PASS compare/Hashtbl/alloc differential: {total}/{total}")
        if args.bench:
            return run_bench(args.sa_bin, workdir)
        return 0
    print(f"FAIL compare/Hashtbl/alloc differential (see {workdir})")
    return 1


if __name__ == "__main__":
    sys.exit(main())
