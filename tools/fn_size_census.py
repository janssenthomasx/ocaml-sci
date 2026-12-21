#!/usr/bin/env python3
"""fn_size_census: full per-function fn-size census of SLA .sa units.

The backend fn-size guard (lib/referee.ml) counts flattened
instructions per function: warn above 2000, reject above 5000 by
default.  A normal build only surfaces the over-warn functions on
stderr, and only the tail of that is usually kept -- so a peak read
off a build log is not a census.  This tool gets every function:

  1. Run `sa check unit.sa --fn-size-warn 1 --fn-size-error HUGE`.
     The guard then warns for every function with size > 1 (a real
     body is at least label+return = 2, so nothing is missed) and
     never rejects, so even >5000 functions are reported, not fatal.
     Sizes are the referee's own flattened-instruction counts, not a
     text-line approximation.
  2. Cross-check completeness two ways: the number of reported
     functions vs function definitions parsed from the .sa text, and
     sum(sizes) vs the total instruction count on check's OK line.
     Both must match for the census to call itself full; any gap is
     reported, not hidden.
  3. Classify against the policy thresholds (--warn/--error,
     default 2000/5000): distribution buckets, over-warn and
     over-error lists, Top-N table, percentiles.

Usage:
  fn_size_census.py --sa BIN [--warn 2000] [--error 5000] [--top 20]
                    [--json out.json] NAME=unit.sa [NAME2=unit2.sa ...]
  fn_size_census.py --sa BIN --self-test

Stdlib only.  Exit 0 if every unit checked OK and both completeness
cross-checks match; 2 on bad input, failed check, or a census gap.
Over-threshold functions are data, not failure (exit stays 0).
"""
import argparse
import collections
import json
import os
import re
import subprocess
import sys
import tempfile
import time

FUNC_RE = re.compile(r"^@([A-Za-z_][\w]*)\((.*)\)\s*->\s*([^:]+):\s*$")
WARN_RE = re.compile(
    r"fn-size-guard: warning: function '([^']+)' has (\d+) instructions")
OK_RE = re.compile(r"OK \((\d+) instructions")
HUGE = 100_000_000
BUCKETS = [(0, 100), (101, 500), (501, 1000), (1001, 1500),
           (1501, 2000), (2001, 3000), (3001, 4000), (4001, 5000),
           (5001, None)]


def text_defined_names(path):
    names = []
    with open(path, encoding="utf-8", errors="ignore") as f:
        for line in f:
            m = FUNC_RE.match(line.rstrip("\n"))
            if m:
                names.append(m.group(1))
    return names


def census_unit(sa_bin, name, path, warn, error, top_n):
    t0 = time.time()
    p = subprocess.run(
        [sa_bin, "check", path,
         "--fn-size-warn", "1", "--fn-size-error", str(HUGE)],
        capture_output=True, text=True)
    sec = time.time() - t0
    fns = [{"name": n, "size": int(s)}
           for n, s in WARN_RE.findall(p.stderr)]
    ok_m = OK_RE.search(p.stdout)
    total_insts = int(ok_m.group(1)) if ok_m else None
    defined = text_defined_names(path)
    reported = collections.Counter(f["name"] for f in fns)
    defined_c = collections.Counter(defined)
    sizes = sorted((f["size"] for f in fns), reverse=True)

    def pct(q):
        if not sizes:
            return None
        asc = sorted(sizes)
        return asc[min(len(asc) - 1, int(q * len(asc)))]

    buckets = []
    for lo, hi in BUCKETS:
        label = f">{lo - 1}" if hi is None else f"{lo}-{hi}"
        buckets.append({
            "range": label,
            "count": sum(1 for s in sizes
                         if s >= lo and (hi is None or s <= hi)),
        })
    over_warn = sorted((f for f in fns if f["size"] > warn),
                       key=lambda f: -f["size"])
    over_error = sorted((f for f in fns if f["size"] > error),
                        key=lambda f: -f["size"])
    row = {
        "name": name,
        "path": os.path.abspath(path),
        "sa_bytes": os.path.getsize(path),
        "check_rc": p.returncode,
        "check_sec": round(sec, 3),
        "check_stderr_tail": p.stderr.strip()[-300:],
        "functions_reported": len(fns),
        "functions_defined_text": len(defined),
        "defined_not_reported": sorted((defined_c - reported).elements()),
        "reported_not_defined_text": sorted(
            (reported - defined_c).elements()),
        "total_instructions_check": total_insts,
        "sum_fn_sizes": sum(sizes),
        "census_full": (
            p.returncode == 0
            and len(fns) == len(defined)
            and not (defined_c - reported)
            and not (reported - defined_c)
            and total_insts is not None
            and sum(sizes) == total_insts),
        "warn_threshold": warn,
        "error_threshold": error,
        "max_size": sizes[0] if sizes else None,
        "median_size": pct(0.5),
        "p90_size": pct(0.9),
        "p99_size": pct(0.99),
        "buckets": buckets,
        "over_warn_count": len(over_warn),
        "over_error_count": len(over_error),
        "over_warn": over_warn,
        "over_error": over_error,
        "top": sorted(fns, key=lambda f: (-f["size"], f["name"]))[:top_n],
    }
    return row


def print_unit(r, top_n):
    print(f"{r['name']}: sa={r['sa_bytes']/1e6:.2f}MB "
          f"fns={r['functions_reported']}/{r['functions_defined_text']} "
          f"insts sum={r['sum_fn_sizes']}/{r['total_instructions_check']} "
          f"full={r['census_full']} check={r['check_sec']:.2f}s rc={r['check_rc']}")
    print(f"  max={r['max_size']} p99={r['p99_size']} p90={r['p90_size']} "
          f"median={r['median_size']} "
          f"over_warn(>{r['warn_threshold']})={r['over_warn_count']} "
          f"over_error(>{r['error_threshold']})={r['over_error_count']}")
    print("  buckets: " + " ".join(
        f"{b['range']}={b['count']}" for b in r["buckets"]))
    if r["defined_not_reported"] or r["reported_not_defined_text"]:
        print(f"  GAP defined-not-reported={r['defined_not_reported'][:10]} "
              f"reported-not-defined={r['reported_not_defined_text'][:10]}")
    print(f"  top{top_n}:")
    for f in r["top"]:
        mark = (" ERROR" if f["size"] > r["error_threshold"]
                else " warn" if f["size"] > r["warn_threshold"] else "")
        print(f"    {f['size']:>6}  {f['name']}{mark}")


# --------------------------------------------------------------- self-test

def chain_fn(name, adds):
    lines = [f"@{name}(a: i64) -> i64:", "L_ENTRY:",
             "    x0 = add a, 1"]
    for i in range(1, adds):
        lines.append(f"    x{i} = add x{i - 1}, 1")
    lines.append(f"    return x{adds - 1}")
    return lines


def self_test(sa_bin):
    """Synthetic units with exactly known sizes (label counts as one
    flattened instruction, verified against the backend): small=2,
    three=4, main=4, big_warn=2007 (>2000, <5000),
    big_error=5007 (>5000: census must still report it, not die)."""
    small = "\n".join([
        "@small(a: i64) -> i64:", "L_ENTRY:", "    return a", "",
        "@three(a: i64) -> i64:", "L_ENTRY:",
        "    x = add a, 1", "    y = add x, 1", "    return y", "",
        "@main() -> i32:", "L_ENTRY:",
        "    r = call @three(1)", "    !r", "    return 0", ""])
    big = "\n".join(chain_fn("big_warn", 2005) + [""] +
                    chain_fn("big_error", 5005) + [""] + [
        "@main() -> i32:", "L_ENTRY:", "    return 0", ""])
    failures = []

    def expect(cond, label):
        print(f"  {'PASS' if cond else 'FAIL'} {label}")
        if not cond:
            failures.append(label)

    with tempfile.TemporaryDirectory() as td:
        for fname, text, checks in [
            ("small.sa", small, [
                ("sizes", {"small": 2, "three": 4, "main": 4}),
                ("full", True), ("over_warn", 2), ("over_error", 2)]),
            ("big.sa", big, [
                ("sizes", {"big_warn": 2007, "big_error": 5007,
                           "main": 2}),
                ("full", True), ("over_warn", 2), ("over_error", 1)]),
        ]:
            path = os.path.join(td, fname)
            with open(path, "w", encoding="utf-8") as f:
                f.write(text)
            # small unit: thresholds 2/3 exercise both tiers on tiny fns
            warn, error = (2, 3) if fname == "small.sa" else (2000, 5000)
            r = census_unit(sa_bin, fname, path, warn, error, 3)
            print(f"self-test {fname}: fns={r['functions_reported']} "
                  f"sum={r['sum_fn_sizes']}/{r['total_instructions_check']} "
                  f"max={r['max_size']}")
            got = {f["name"]: f["size"] for f in r["top"]}
            for label, want in checks:
                if label == "sizes":
                    expect(got == want, f"{fname} exact sizes {want} got {got}")
                elif label == "full":
                    expect(r["census_full"] == want,
                           f"{fname} census_full={want}")
                else:
                    expect(r[f"{label}_count"] == want,
                           f"{fname} {label}={want} got {r[f'{label}_count']}")
            bucket_total = sum(b["count"] for b in r["buckets"])
            expect(bucket_total == r["functions_reported"],
                   f"{fname} buckets sum to function count")
    print("self-test:", "ALL PASS" if not failures else f"FAILURES {failures}")
    return 0 if not failures else 2


# ------------------------------------------------------------------- main

def main(argv):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--sa", required=True, help="path to sa binary")
    ap.add_argument("--warn", type=int, default=2000)
    ap.add_argument("--error", type=int, default=5000)
    ap.add_argument("--top", type=int, default=20)
    ap.add_argument("--json", default=None)
    ap.add_argument("--self-test", action="store_true")
    ap.add_argument("units", nargs="*", help="NAME=unit.sa")
    args = ap.parse_args(argv)

    if args.self_test:
        return self_test(args.sa)
    if not (0 < args.warn < args.error):
        print("error: need 0 < warn < error", file=sys.stderr)
        return 2
    if not args.units:
        print("error: no units (want NAME=unit.sa)", file=sys.stderr)
        return 2
    rows = []
    ok = True
    for spec in args.units:
        m = re.match(r"^([^=]+)=(.+)$", spec)
        if not m:
            print(f"error: bad unit spec {spec!r}", file=sys.stderr)
            return 2
        name, path = m.group(1), m.group(2)
        r = census_unit(args.sa, name, path, args.warn, args.error,
                        args.top)
        print_unit(r, args.top)
        rows.append(r)
        ok = ok and r["census_full"]
    report = {
        "warn_threshold": args.warn,
        "error_threshold": args.error,
        "units": rows,
        "totals": {
            "units": len(rows),
            "functions": sum(r["functions_reported"] for r in rows),
            "over_warn": sum(r["over_warn_count"] for r in rows),
            "over_error": sum(r["over_error_count"] for r in rows),
            "all_census_full": all(r["census_full"] for r in rows),
        },
    }
    t = report["totals"]
    print(f"TOTAL units={t['units']} fns={t['functions']} "
          f"over_warn={t['over_warn']} over_error={t['over_error']} "
          f"all_full={t['all_census_full']}")
    if args.json:
        with open(args.json, "w", encoding="utf-8") as f:
            json.dump(report, f, indent=2, ensure_ascii=False)
    return 0 if ok else 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
