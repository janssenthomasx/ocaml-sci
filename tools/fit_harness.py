#!/usr/bin/env python3
"""fit_harness: split-fitting input side for the SLA 274-unit manifest.

Two modes:

  fit      Read a units manifest (JSON: a list, or {"units": [...]};
           each unit has name/unit, sa_bytes, and optionally
           backend_sec), fit backend_sec ~ a + b*sa_bytes on the units
           that carry a measured backend_sec, predict the rest, then
           for each requested --jobs value compute an LPT (longest
           processing time first) parallel schedule: makespan, lower
           bound, speedup/efficiency, per-worker load, bottleneck
           unit.  Units longer than the target makespan are flagged
           as split candidates with a piece count and the estimated
           makespan after splitting them (plus per-piece overhead).

  measure  Self-check / manifest producer: for each given .sa unit run
           `sa build-asm --object --emit-obj --cache-dir DIR
           --out-dir DIR` cold (fresh cache) and hot (same cache),
           record sa_bytes, cold/hot wall seconds, .o size and
           sha256, and whether cold/hot .o bytes are identical.
           Emits a manifest JSON that `fit` consumes directly
           (backend_sec = cold seconds).

Usage:
  fit_harness.py fit manifest.json [--jobs 1,2,4,8]
                     [--target-sec 60] [--split-overhead-sec 0.05]
                     [--json out.json]
  fit_harness.py measure --sa BIN --work-dir DIR
                     [--name NAME] unit.sa [unit2.sa ...]
                     [--json manifest.json]

Stdlib only.  Exit 0 on success, 2 on bad input / failed build /
cold-hot byte mismatch in measure mode.
"""
import argparse
import hashlib
import json
import math
import os
import shutil
import subprocess
import sys
import time


# ---------------------------------------------------------------- fit

def load_manifest(path):
    with open(path) as f:
        data = json.load(f)
    units = data["units"] if isinstance(data, dict) else data
    out = []
    for i, u in enumerate(units):
        name = u.get("name") or u.get("unit") or u.get("path") or f"unit{i}"
        sa_bytes = u.get("sa_bytes")
        if sa_bytes is None and u.get("path") and os.path.exists(u["path"]):
            sa_bytes = os.path.getsize(u["path"])
        if sa_bytes is None:
            raise ValueError(f"unit {name}: missing sa_bytes")
        sec = u.get("backend_sec")
        out.append({
            "name": str(name),
            "sa_bytes": int(sa_bytes),
            "backend_sec": float(sec) if sec is not None else None,
        })
    if not out:
        raise ValueError("manifest has no units")
    return out


def linfit(points):
    """Least squares y = a + b*x; returns (a, b, r2) or None."""
    n = len(points)
    if n < 2:
        return None
    sx = sum(p[0] for p in points)
    sy = sum(p[1] for p in points)
    sxx = sum(p[0] * p[0] for p in points)
    sxy = sum(p[0] * p[1] for p in points)
    denom = n * sxx - sx * sx
    if denom == 0:
        return None
    b = (n * sxy - sx * sy) / denom
    a = (sy - b * sx) / n
    mean_y = sy / n
    ss_tot = sum((p[1] - mean_y) ** 2 for p in points)
    ss_res = sum((p[1] - (a + b * p[0])) ** 2 for p in points)
    r2 = 1.0 - ss_res / ss_tot if ss_tot > 0 else 1.0
    return a, b, r2


def lpt_schedule(items, jobs):
    """items: [(name, sec)]; greedy longest-first onto least-loaded
    worker.  Returns (makespan, loads, assignment)."""
    workers = [[] for _ in range(jobs)]
    loads = [0.0] * jobs
    for name, sec in sorted(items, key=lambda t: -t[1]):
        w = min(range(jobs), key=lambda i: loads[i])
        workers[w].append(name)
        loads[w] += sec
    return max(loads) if loads else 0.0, loads, workers


def fit(units, jobs_list, target_sec, split_overhead):
    measured = [(u["sa_bytes"], u["backend_sec"]) for u in units
                if u["backend_sec"] is not None]
    model = linfit(measured)
    # Fallback rate if <2 measured points: single-point rate, else
    # a conservative 3 MB/s placeholder flagged as unmeasured.
    rate = None
    if model is None and len(measured) == 1 and measured[0][0] > 0:
        rate = measured[0][1] / measured[0][0]
    for u in units:
        if u["backend_sec"] is not None:
            u["sec"] = u["backend_sec"]
            u["sec_source"] = "measured"
        elif model is not None:
            u["sec"] = max(0.0, model[0] + model[1] * u["sa_bytes"])
            u["sec_source"] = "fit"
        elif rate is not None:
            u["sec"] = rate * u["sa_bytes"]
            u["sec_source"] = "rate"
        else:
            u["sec"] = u["sa_bytes"] / 3.0e6
            u["sec_source"] = "placeholder-3MBps"

    total = sum(u["sec"] for u in units)
    biggest = max(units, key=lambda u: u["sec"])
    report = {
        "units": len(units),
        "total_sa_bytes": sum(u["sa_bytes"] for u in units),
        "total_backend_sec": round(total, 3),
        "measured_units": len(measured),
        "model": None,
        "biggest_unit": {"name": biggest["name"],
                         "sa_bytes": biggest["sa_bytes"],
                         "sec": round(biggest["sec"], 3),
                         "sec_source": biggest["sec_source"]},
        "schedules": [],
        "split_candidates": [],
    }
    if model is not None:
        a, b, r2 = model
        report["model"] = {
            "intercept_sec": round(a, 6),
            "sec_per_mb": round(b * 1e6, 4),
            "mb_per_sec": round(1.0 / (b * 1e6), 3) if b > 0 else None,
            "r2": round(r2, 4),
            "fit_points": len(measured),
        }

    items = [(u["name"], u["sec"]) for u in units]
    for jobs in jobs_list:
        makespan, loads, _ = lpt_schedule(items, jobs)
        lower = max(total / jobs, biggest["sec"])
        report["schedules"].append({
            "jobs": jobs,
            "makespan_sec": round(makespan, 3),
            "lower_bound_sec": round(lower, 3),
            "speedup_vs_serial": round(total / makespan, 3) if makespan else None,
            "efficiency": round(total / (jobs * makespan), 3) if makespan else None,
            "worker_loads_sec": [round(x, 3) for x in loads],
            "meets_target": (makespan <= target_sec) if target_sec else None,
        })

    # Split suggestion: any unit longer than the target makespan (or,
    # without a target, longer than the best-jobs lower bound) caps
    # the whole build; suggest cutting it into ceil(sec/target)
    # pieces and re-run LPT with the pieces to price the gain.
    ref_jobs = max(jobs_list)
    threshold = target_sec if target_sec else max(total / ref_jobs,
                                                  biggest["sec"])
    split_items = []
    for u in units:
        if u["sec"] > threshold and threshold > 0:
            pieces = math.ceil(u["sec"] / threshold)
            piece_sec = u["sec"] / pieces + split_overhead
            report["split_candidates"].append({
                "name": u["name"],
                "sa_bytes": u["sa_bytes"],
                "sec": round(u["sec"], 3),
                "suggested_pieces": pieces,
                "piece_sec_est": round(piece_sec, 3),
            })
            split_items += [(f"{u['name']}#{i+1}", piece_sec)
                            for i in range(pieces)]
        else:
            split_items.append((u["name"], u["sec"]))
    if report["split_candidates"]:
        before, _, _ = lpt_schedule(items, ref_jobs)
        after, loads, _ = lpt_schedule(split_items, ref_jobs)
        report["split_estimate"] = {
            "jobs": ref_jobs,
            "threshold_sec": round(threshold, 3),
            "split_overhead_sec_per_piece": split_overhead,
            "makespan_before_sec": round(before, 3),
            "makespan_after_sec": round(after, 3),
            "worker_loads_sec": [round(x, 3) for x in loads],
        }
    report["unit_secs"] = [
        {"name": u["name"], "sa_bytes": u["sa_bytes"],
         "sec": round(u["sec"], 3), "sec_source": u["sec_source"]}
        for u in sorted(units, key=lambda u: -u["sec"])]
    return report


def print_fit(r, target_sec):
    print(f"units={r['units']} total_sa={r['total_sa_bytes']/1e6:.1f}MB "
          f"total_backend={r['total_backend_sec']:.2f}s "
          f"measured={r['measured_units']}")
    if r["model"]:
        m = r["model"]
        print(f"fit backend_sec = {m['intercept_sec']:.4f} + "
              f"{m['sec_per_mb']:.4f}s/MB  ({m['mb_per_sec']} MB/s, "
              f"R2={m['r2']}, points={m['fit_points']})")
    b = r["biggest_unit"]
    print(f"biggest: {b['name']} {b['sa_bytes']/1e6:.2f}MB "
          f"{b['sec']:.2f}s ({b['sec_source']})")
    print(f"{'jobs':>5} {'makespan':>10} {'lower_bd':>10} "
          f"{'speedup':>8} {'effic':>6}  worker loads (s)")
    for s in r["schedules"]:
        print(f"{s['jobs']:>5} {s['makespan_sec']:>9.2f}s "
              f"{s['lower_bound_sec']:>9.2f}s "
              f"{s['speedup_vs_serial']:>7.2f}x {s['efficiency']:>6.2f}  "
              + " ".join(f"{x:.1f}" for x in s["worker_loads_sec"])
              + (f"  target {target_sec}s: "
                 f"{'OK' if s['meets_target'] else 'MISS'}"
                 if target_sec else ""))
    if r["split_candidates"]:
        print("split candidates (unit sec > threshold):")
        for c in r["split_candidates"]:
            print(f"  {c['name']}: {c['sec']:.2f}s "
                  f"({c['sa_bytes']/1e6:.2f}MB) -> {c['suggested_pieces']} "
                  f"pieces x ~{c['piece_sec_est']:.2f}s")
        e = r["split_estimate"]
        print(f"split estimate @jobs={e['jobs']}: makespan "
              f"{e['makespan_before_sec']:.2f}s -> "
              f"{e['makespan_after_sec']:.2f}s")
    else:
        print("split candidates: none above threshold")


# ------------------------------------------------------------ measure

def sha256_file(path):
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def measure(sa_bin, work_dir, specs):
    """specs: [(name, path)].  Cold = fresh cache dir, hot = rerun
    against the same cache.  Returns manifest dict."""
    os.makedirs(work_dir, exist_ok=True)
    units = []
    ok = True
    for name, path in specs:
        cache = os.path.join(work_dir, f"cache-{name}")
        out_cold = os.path.join(work_dir, f"out-cold-{name}")
        out_hot = os.path.join(work_dir, f"out-hot-{name}")
        for d in (cache, out_cold, out_hot):
            shutil.rmtree(d, ignore_errors=True)
            os.makedirs(d)
        row = {"name": name, "path": os.path.abspath(path),
               "sa_bytes": os.path.getsize(path)}
        for label, out_dir in (("cold", out_cold), ("hot", out_hot)):
            t0 = time.time()
            p = subprocess.run(
                [sa_bin, "build-asm", path, "--object", "--emit-obj",
                 "--cache-dir", cache, "--out-dir", out_dir],
                capture_output=True, text=True)
            row[f"{label}_sec"] = round(time.time() - t0, 3)
            row[f"{label}_rc"] = p.returncode
            row[f"{label}_stderr_tail"] = p.stderr.strip()[-300:]
            objs = [os.path.join(out_dir, f) for f in os.listdir(out_dir)
                    if f.endswith(".o")]
            if p.returncode != 0 or len(objs) != 1:
                ok = False
                row[f"{label}_obj"] = None
            else:
                row[f"{label}_obj_bytes"] = os.path.getsize(objs[0])
                row[f"{label}_obj_sha256"] = sha256_file(objs[0])
        row["obj_byte_identical"] = (
            row.get("cold_obj_sha256") is not None
            and row.get("cold_obj_sha256") == row.get("hot_obj_sha256"))
        if not row["obj_byte_identical"]:
            ok = False
        row["backend_sec"] = row["cold_sec"]
        units.append(row)
        print(f"{name}: sa={row['sa_bytes']/1e6:.2f}MB "
              f"cold={row['cold_sec']:.2f}s hot={row['hot_sec']:.2f}s "
              f"obj={row.get('cold_obj_bytes')}B "
              f"identical={row['obj_byte_identical']}")
    return {"units": units}, ok


# ---------------------------------------------------------------- main

def main(argv):
    ap = argparse.ArgumentParser(description=__doc__)
    sub = ap.add_subparsers(dest="mode", required=True)
    f = sub.add_parser("fit")
    f.add_argument("manifest")
    f.add_argument("--jobs", default="1,2,4,8")
    f.add_argument("--target-sec", type=float, default=None)
    f.add_argument("--split-overhead-sec", type=float, default=0.05)
    f.add_argument("--json", default=None)
    m = sub.add_parser("measure")
    m.add_argument("--sa", required=True, help="path to sa binary")
    m.add_argument("--work-dir", required=True)
    m.add_argument("--name", action="append", default=[],
                   help="NAME=path or NAME (paired in order)")
    m.add_argument("--json", default=None)
    m.add_argument("units", nargs="*")
    args = ap.parse_args(argv)

    if args.mode == "fit":
        try:
            units = load_manifest(args.manifest)
            jobs_list = [int(x) for x in args.jobs.split(",") if x.strip()]
        except (OSError, ValueError, KeyError, json.JSONDecodeError) as e:
            print(f"error: {e}", file=sys.stderr)
            return 2
        report = fit(units, jobs_list, args.target_sec,
                     args.split_overhead_sec)
        print_fit(report, args.target_sec)
        if args.json:
            with open(args.json, "w") as fh:
                json.dump(report, fh, indent=2, ensure_ascii=False)
        return 0

    specs = []
    named = {}
    for item in args.name:
        if "=" in item:
            k, v = item.split("=", 1)
            named[os.path.abspath(v)] = k
            specs.append((k, v))
    for path in args.units:
        if os.path.abspath(path) not in named:
            base = os.path.splitext(os.path.basename(path))[0]
            specs.append((base, path))
    if not specs:
        print("error: no units to measure", file=sys.stderr)
        return 2
    manifest, ok = measure(args.sa, args.work_dir, specs)
    if args.json:
        with open(args.json, "w") as fh:
            json.dump(manifest, fh, indent=2, ensure_ascii=False)
    return 0 if ok else 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
