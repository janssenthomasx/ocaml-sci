#!/usr/bin/env python3
"""split_apply: really split big SLA .sa units and self-check the pieces.

Companion to fit_harness.py.  fit_harness only *estimates* a split
(piece count + LPT makespan).  This tool applies it:

  1. Split each unit into N pieces at function boundaries, contiguous
     in original order, balanced by function byte size.  Each piece
     carries: all original @extern declarations, only the @const
     declarations its functions reference, and synthesized @extern
     declarations (signature copied verbatim from the definition)
     for callees defined in another piece.
  2. Per piece, run `sa build-asm --object --emit-obj` cold (fresh
     cache) and hot (same cache); record wall seconds, .o size and
     sha256, cold/hot byte identity.  The unsliced unit is built the
     same way as the equivalence baseline.
  3. Equivalence: `ld -r` the piece .o files into one combined .o and
     compare against the unsliced .o -- byte identity first; if not
     identical, symbol-level diff (defined/undefined symbol sets,
     per-symbol sizes, section sizes, relocation count) so the gap
     is quantified instead of claimed away.  Expected sources of
     difference: cross-piece calls can no longer be inlined, const
     rodata is duplicated per referencing piece, symbol/section
     layout order differs.
  4. Makespan: run all pieces plus any --extra unsliced units through
     a --jobs-wide process pool, cold cache per item, repeated
     --repeat times; report each makespan and the median, to compare
     against the fit_harness estimate.

Usage:
  split_apply.py --sa BIN --work-dir DIR [--jobs 4] [--repeat 3]
                 [--json out.json]
                 NAME=unit.sa:PIECES [NAME2=unit2.sa:PIECES ...]
                 [--extra NAME=unit.sa ...]

Stdlib only.  Exit 0 if every build succeeded and cold/hot .o bytes
match per piece; equivalence byte-identity is reported, not required
(a mismatch is data, exit stays 0).  Exit 2 on bad input / failed
build / cold-hot mismatch.
"""
import argparse
import concurrent.futures
import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
import time

FUNC_RE = re.compile(r"^@([A-Za-z_][\w]*)\((.*)\)\s*->\s*([^:]+):\s*$")
CALL_RE = re.compile(r"call @([A-Za-z_][\w]*)")
CONST_REF_RE = re.compile(r"&(SLA_STR_\d+)\b")


def sha256_file(path):
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


# ---------------------------------------------------------------- split

def parse_unit(path):
    """Return (extern_lines, const_lines{name:line}, functions).

    functions: list of dicts {name, header, lines, bytes, calls, consts}
    in original order.  Function body runs until the next function
    header; interleaved @extern lines inside that span are lifted out
    into extern_lines (they are declarations, not body)."""
    with open(path, encoding="utf-8", errors="ignore") as f:
        lines = f.read().splitlines()
    externs = []
    consts = {}
    functions = []
    cur = None
    for line in lines:
        if line.startswith("@extern "):
            externs.append(line)
            continue
        if line.startswith("@const "):
            m = re.match(r"@const\s+([A-Za-z_][\w]*)", line)
            if m:
                consts[m.group(1)] = line
            continue
        m = FUNC_RE.match(line)
        if m:
            cur = {"name": m.group(1), "header": line, "lines": [line]}
            functions.append(cur)
            continue
        if cur is not None:
            cur["lines"].append(line)
        # lines before the first function (comments/blanks) are dropped;
        # consts/externs above already captured the declarations.
    for fn in functions:
        # trim trailing blank lines of the block
        while fn["lines"] and not fn["lines"][-1].strip():
            fn["lines"].pop()
        text = "\n".join(fn["lines"])
        fn["bytes"] = len(text.encode()) + 1
        fn["calls"] = set(CALL_RE.findall(text))
        fn["consts"] = set(CONST_REF_RE.findall(text))
    return externs, consts, functions


def split_unit(name, path, pieces, out_dir):
    externs, consts, functions = parse_unit(path)
    if not functions:
        raise ValueError(f"{name}: no functions found in {path}")
    total = sum(fn["bytes"] for fn in functions)
    target = total / pieces
    # contiguous chunks, cut when adding the next function would move
    # further from the target than cutting now (keep >=1 fn per piece,
    # and enough functions left for the remaining pieces).
    chunks = []
    cur, cur_bytes = [], 0
    for i, fn in enumerate(functions):
        remaining_pieces = pieces - len(chunks) - 1
        remaining_fns = len(functions) - i
        if (cur and remaining_pieces > 0
                and remaining_fns > remaining_pieces
                and abs(cur_bytes + fn["bytes"] - target)
                > abs(cur_bytes - target)
                and cur_bytes >= target * 0.5):
            chunks.append(cur)
            cur, cur_bytes = [], 0
        cur.append(fn)
        cur_bytes += fn["bytes"]
    chunks.append(cur)
    # if balancing produced fewer chunks than asked (tiny unit), pad
    # by splitting the largest chunk; not expected for big units.
    while len(chunks) < pieces:
        big = max(range(len(chunks)), key=lambda i: len(chunks[i]))
        if len(chunks[big]) < 2:
            break
        half = len(chunks[big]) // 2
        chunks.insert(big + 1, chunks[big][half:])
        chunks[big] = chunks[big][:half]

    defined_in = {}
    for idx, chunk in enumerate(chunks):
        for fn in chunk:
            defined_in[fn["name"]] = idx
    sig = {fn["name"]: fn["header"] for fn in functions}

    os.makedirs(out_dir, exist_ok=True)
    piece_rows = []
    for idx, chunk in enumerate(chunks):
        own = {fn["name"] for fn in chunk}
        cross = sorted({c for fn in chunk for c in fn["calls"]
                        if c in defined_in and c not in own})
        used_consts = sorted({c for fn in chunk for c in fn["consts"]
                              if c in consts},
                             key=lambda c: int(c.rsplit("_", 1)[1]))
        out = [f"// split_apply piece {idx + 1}/{len(chunks)} of {name}"]
        out.extend(externs)
        for callee in cross:
            # definition header "@foo(a: ptr) -> void:" ->
            # "@extern foo(a: ptr) -> void"
            out.append("@extern " + sig[callee][1:].rstrip(":").rstrip())
        out.extend(consts[c] for c in used_consts)
        out.append("")
        for fn in chunk:
            out.extend(fn["lines"])
            out.append("")
        piece_path = os.path.join(out_dir, f"{name}_p{idx + 1}.sa")
        with open(piece_path, "w", encoding="utf-8") as f:
            f.write("\n".join(out))
        piece_rows.append({
            "name": f"{name}_p{idx + 1}",
            "path": os.path.abspath(piece_path),
            "sa_bytes": os.path.getsize(piece_path),
            "functions": len(chunk),
            "first_function": chunk[0]["name"],
            "last_function": chunk[-1]["name"],
            "cross_piece_callees": len(cross),
            "consts_carried": len(used_consts),
        })
    return {
        "name": name,
        "path": os.path.abspath(path),
        "sa_bytes": os.path.getsize(path),
        "functions": len(functions),
        "externs": len(externs),
        "consts": len(consts),
        "pieces": piece_rows,
    }


# ---------------------------------------------------------------- build

def build_one(sa_bin, sa_path, cache_dir, out_dir):
    """One cold-or-hot build-asm --object run; returns row dict."""
    os.makedirs(cache_dir, exist_ok=True)
    os.makedirs(out_dir, exist_ok=True)
    t0 = time.time()
    p = subprocess.run(
        [sa_bin, "build-asm", sa_path, "--object", "--emit-obj",
         "--cache-dir", cache_dir, "--out-dir", out_dir],
        capture_output=True, text=True)
    sec = time.time() - t0
    objs = [os.path.join(out_dir, f) for f in os.listdir(out_dir)
            if f.endswith(".o")]
    row = {"sec": round(sec, 3), "rc": p.returncode,
           "stderr_tail": p.stderr.strip()[-300:]}
    if p.returncode == 0 and len(objs) == 1:
        row["obj_path"] = os.path.abspath(objs[0])
        row["obj_bytes"] = os.path.getsize(objs[0])
        row["obj_sha256"] = sha256_file(objs[0])
    else:
        row["obj_path"] = None
        row["objs_found"] = len(objs)
    return row


def measure_cold_hot(sa_bin, work_dir, name, sa_path):
    cache = os.path.join(work_dir, f"cache-{name}")
    shutil.rmtree(cache, ignore_errors=True)
    cold = build_one(sa_bin, sa_path, cache,
                     os.path.join(work_dir, f"out-cold-{name}"))
    hot = build_one(sa_bin, sa_path, cache,
                    os.path.join(work_dir, f"out-hot-{name}"))
    return {
        "cold_sec": cold["sec"], "hot_sec": hot["sec"],
        "cold_rc": cold["rc"], "hot_rc": hot["rc"],
        "cold_obj_bytes": cold.get("obj_bytes"),
        "hot_obj_bytes": hot.get("obj_bytes"),
        "cold_obj_sha256": cold.get("obj_sha256"),
        "hot_obj_sha256": hot.get("obj_sha256"),
        "cold_obj_path": cold.get("obj_path"),
        "obj_byte_identical_cold_hot": (
            cold.get("obj_sha256") is not None
            and cold.get("obj_sha256") == hot.get("obj_sha256")),
        "stderr_tail": cold["stderr_tail"] or hot["stderr_tail"],
    }


# ------------------------------------------------------------ equivalence

def nm_symbols(obj):
    """{name: (type, addr)} for defined, set of undefined names.

    The backend leaves st_size = 0 on every symbol, so per-function
    extent is derived from sorted .text symbol addresses instead
    (next distinct address minus this address)."""
    out = subprocess.run(["nm", obj], capture_output=True,
                         text=True).stdout
    defined, undefined = {}, set()
    for line in out.splitlines():
        parts = line.split()
        if len(parts) == 2 and parts[0] == "U":
            undefined.add(parts[1])
        elif len(parts) == 3:
            try:
                defined[parts[2]] = (parts[1], int(parts[0], 16))
            except ValueError:
                defined[parts[2]] = (parts[1], None)
    return defined, undefined


def text_extents(obj, defined):
    """{name: extent_bytes} for T symbols, from address gaps."""
    text_size = section_sizes(obj).get(".text", 0)
    addrs = sorted({addr for typ, addr in defined.values()
                    if typ == "T" and addr is not None})
    extent_of_addr = {}
    for i, addr in enumerate(addrs):
        nxt = addrs[i + 1] if i + 1 < len(addrs) else text_size
        extent_of_addr[addr] = nxt - addr
    return {name: extent_of_addr[addr]
            for name, (typ, addr) in defined.items()
            if typ == "T" and addr in extent_of_addr}


def section_sizes(obj):
    out = subprocess.run(["readelf", "-S", "-W", obj],
                         capture_output=True, text=True).stdout
    sizes = {}
    for line in out.splitlines():
        m = re.match(r"\s*\[\s*\d+\]\s+(\S+)\s+\S+\s+[0-9a-f]+\s+"
                     r"[0-9a-f]+\s+([0-9a-f]+)", line)
        if m:
            sizes[m.group(1)] = int(m.group(2), 16)
    return sizes


def reloc_count(obj):
    out = subprocess.run(["readelf", "-r", "-W", obj],
                         capture_output=True, text=True).stdout
    return sum(1 for line in out.splitlines()
               if re.match(r"^[0-9a-f]{12,}\s", line))


def equivalence(work_dir, name, piece_objs, unsliced_obj):
    combined = os.path.join(work_dir, f"{name}-combined.o")
    p = subprocess.run(["ld", "-r", "-o", combined] + piece_objs,
                       capture_output=True, text=True)
    row = {"ld_r_rc": p.returncode,
           "ld_r_stderr_tail": p.stderr.strip()[-300:]}
    if p.returncode != 0:
        return row
    row["combined_obj_bytes"] = os.path.getsize(combined)
    row["combined_obj_sha256"] = sha256_file(combined)
    row["unsliced_obj_bytes"] = os.path.getsize(unsliced_obj)
    row["unsliced_obj_sha256"] = sha256_file(unsliced_obj)
    row["byte_identical"] = (row["combined_obj_sha256"]
                             == row["unsliced_obj_sha256"])

    c_def, c_undef = nm_symbols(combined)
    u_def, u_undef = nm_symbols(unsliced_obj)
    # local const symbols (type r) may repeat names across pieces;
    # nm dict collapses them, so count them separately by type.
    def type_counts(obj):
        out = subprocess.run(["nm", obj], capture_output=True,
                             text=True).stdout
        counts = {}
        for line in out.splitlines():
            parts = line.split()
            if len(parts) >= 2:
                t = parts[-2]
                counts[t] = counts.get(t, 0) + 1
        return counts
    row["symbol_type_counts_combined"] = type_counts(combined)
    row["symbol_type_counts_unsliced"] = type_counts(unsliced_obj)
    row["defined_only_in_combined"] = sorted(set(c_def) - set(u_def))
    row["defined_only_in_unsliced"] = sorted(set(u_def) - set(c_def))
    row["undefined_only_in_combined"] = sorted(c_undef - u_undef)
    row["undefined_only_in_unsliced"] = sorted(u_undef - c_undef)
    c_ext = text_extents(combined, c_def)
    u_ext = text_extents(unsliced_obj, u_def)
    # sa_f_<name> aliases share the address/extent of <name>; compare
    # primary symbols only so each function counts once.
    primaries = sorted(s for s in set(c_ext) & set(u_ext)
                       if not s.startswith("sa_f_"))
    size_diff = []
    for sym in primaries:
        cs, us = c_ext[sym], u_ext[sym]
        if cs != us:
            size_diff.append({"symbol": sym, "combined": cs,
                              "unsliced": us, "delta": cs - us})
    row["defined_symbols_compared"] = len(primaries)
    row["symbols_with_size_diff"] = len(size_diff)
    row["size_diff_total_delta"] = sum(d["delta"] for d in size_diff)
    row["size_diff_largest"] = sorted(
        size_diff, key=lambda d: -abs(d["delta"]))[:10]
    c_sec, u_sec = section_sizes(combined), section_sizes(unsliced_obj)
    row["section_sizes"] = {
        s: {"combined": c_sec.get(s), "unsliced": u_sec.get(s)}
        for s in sorted(set(c_sec) | set(u_sec))
        if c_sec.get(s) != u_sec.get(s)}
    row["reloc_count_combined"] = reloc_count(combined)
    row["reloc_count_unsliced"] = reloc_count(unsliced_obj)
    return row


# --------------------------------------------------------------- makespan

def makespan_run(sa_bin, work_dir, items, jobs, run_idx):
    """items: [(name, sa_path)]; cold build each in a jobs-wide pool."""
    run_dir = os.path.join(work_dir, f"makespan-{run_idx}")
    shutil.rmtree(run_dir, ignore_errors=True)
    os.makedirs(run_dir)

    def one(item):
        name, path = item
        return name, build_one(sa_bin, path,
                               os.path.join(run_dir, f"cache-{name}"),
                               os.path.join(run_dir, f"out-{name}"))

    t0 = time.time()
    with concurrent.futures.ThreadPoolExecutor(max_workers=jobs) as ex:
        results = dict(ex.map(one, items))
    wall = time.time() - t0
    return {
        "run": run_idx,
        "makespan_sec": round(wall, 3),
        "items": {n: {"sec": r["sec"], "rc": r["rc"],
                      "obj_bytes": r.get("obj_bytes")}
                  for n, r in sorted(results.items())},
        "all_rc0": all(r["rc"] == 0 for r in results.values()),
    }


# ------------------------------------------------------------------- main

def main(argv):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--sa", required=True, help="path to sa binary")
    ap.add_argument("--work-dir", required=True)
    ap.add_argument("--jobs", default="4",
                    help="comma list, e.g. 1,2,4")
    ap.add_argument("--repeat", type=int, default=3)
    ap.add_argument("--json", default=None)
    ap.add_argument("--extra", action="append", default=[],
                    help="NAME=unit.sa unsliced unit joining the pool")
    ap.add_argument("units", nargs="+",
                    help="NAME=unit.sa:PIECES to split")
    args = ap.parse_args(argv)

    os.makedirs(args.work_dir, exist_ok=True)
    jobs_list = [int(x) for x in str(args.jobs).split(",") if x.strip()]
    report = {"jobs": jobs_list, "units": [], "extras": []}
    ok = True
    pool_items = []

    for spec in args.units:
        m = re.match(r"^([^=]+)=(.+):(\d+)$", spec)
        if not m:
            print(f"error: bad unit spec {spec!r} "
                  "(want NAME=unit.sa:PIECES)", file=sys.stderr)
            return 2
        name, path, pieces = m.group(1), m.group(2), int(m.group(3))
        unit = split_unit(name, path, pieces,
                          os.path.join(args.work_dir, "pieces"))
        print(f"{name}: {unit['sa_bytes']/1e6:.2f}MB "
              f"{unit['functions']} fns -> {pieces} pieces")
        for piece in unit["pieces"]:
            piece.update(measure_cold_hot(
                args.sa, args.work_dir, piece["name"], piece["path"]))
            ok = ok and piece["obj_byte_identical_cold_hot"]
            pool_items.append((piece["name"], piece["path"]))
            print(f"  {piece['name']}: sa={piece['sa_bytes']/1e6:.2f}MB "
                  f"fns={piece['functions']} "
                  f"cross={piece['cross_piece_callees']} "
                  f"cold={piece['cold_sec']:.2f}s "
                  f"hot={piece['hot_sec']:.2f}s "
                  f"obj={piece['cold_obj_bytes']}B "
                  f"cold/hot identical="
                  f"{piece['obj_byte_identical_cold_hot']}")
        unit["unsliced"] = measure_cold_hot(args.sa, args.work_dir,
                                            name, path)
        ok = ok and unit["unsliced"]["obj_byte_identical_cold_hot"]
        print(f"  {name} unsliced: cold={unit['unsliced']['cold_sec']:.2f}s "
              f"hot={unit['unsliced']['hot_sec']:.2f}s "
              f"obj={unit['unsliced']['cold_obj_bytes']}B")
        unit["equivalence"] = equivalence(
            args.work_dir, name,
            [p["cold_obj_path"] for p in unit["pieces"]],
            unit["unsliced"]["cold_obj_path"])
        eq = unit["equivalence"]
        print(f"  equivalence: byte_identical={eq.get('byte_identical')} "
              f"combined={eq.get('combined_obj_bytes')}B "
              f"unsliced={eq.get('unsliced_obj_bytes')}B "
              f"def-only-combined={len(eq.get('defined_only_in_combined', []))} "
              f"def-only-unsliced={len(eq.get('defined_only_in_unsliced', []))} "
              f"undef-only-combined={eq.get('undefined_only_in_combined')} "
              f"size-diff-symbols={eq.get('symbols_with_size_diff')}/"
              f"{eq.get('defined_symbols_compared')} "
              f"delta={eq.get('size_diff_total_delta')}B")
        report["units"].append(unit)

    for spec in args.extra:
        m = re.match(r"^([^=]+)=(.+)$", spec)
        if not m:
            print(f"error: bad extra spec {spec!r}", file=sys.stderr)
            return 2
        name, path = m.group(1), m.group(2)
        report["extras"].append(
            {"name": name, "path": os.path.abspath(path),
             "sa_bytes": os.path.getsize(path)})
        pool_items.append((name, path))

    report["pool_items"] = [n for n, _ in pool_items]
    report["makespan"] = {}
    for jobs in jobs_list:
        runs = []
        for i in range(args.repeat):
            run = makespan_run(args.sa, args.work_dir, pool_items,
                               jobs, f"j{jobs}-{i + 1}")
            ok = ok and run["all_rc0"]
            runs.append(run)
            print(f"makespan run{i + 1} jobs={jobs} "
                  f"items={len(pool_items)}: {run['makespan_sec']:.2f}s "
                  + " ".join(f"{n}={r['sec']:.2f}"
                             for n, r in run["items"].items()))
        spans = sorted(r["makespan_sec"] for r in runs)
        median = spans[len(spans) // 2] if spans else None
        report["makespan"][str(jobs)] = {"runs": runs,
                                         "median_sec": median}
        print(f"makespan jobs={jobs} median: {median}s")

    if args.json:
        with open(args.json, "w", encoding="utf-8") as f:
            json.dump(report, f, indent=2, ensure_ascii=False)
    return 0 if ok else 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
