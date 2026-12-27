#!/usr/bin/env python3
"""cold38a subset runner (static prep 2026-12-27, muse98518).
Default/--plan/--self-check: NO build, no compiler run.
--run: only when MemAvailable>=4GB; baseline vs candidate binaries,
8-unit subset (subset8.txt, same as cold33-37), 12 interleaved rounds,
jobs1, SA_TIMING; then md5gate38a on r1/r6/r12 .o dirs.
Usage:
  run_subset38a.py --self-check
  run_subset38a.py --plan --baseline <exe> --candidate <exe>
  run_subset38a.py --run  --baseline <exe> --candidate <exe> [--rounds 12]
Probes (probes/*.sa) are run separately via build-asm md5 compare once
binaries exist; see README-cold38a.md. This script never edits source."""
import argparse, collections, os, pathlib, re, shutil, subprocess, sys
W = pathlib.Path(__file__).resolve().parent
UNITS = [l.strip() for l in open(W / "subset8.txt") if l.strip()]
# expected duplicate direct-call edges per probe: (caller,callee)->count
EXPECTED = {
 "dup_self.sa": {("count","count"):2, ("main","count"):2},
 "mutual_dup.sa": {("is_even","is_odd"):2, ("is_odd","is_even"):2,
                   ("main","is_even"):1, ("main","is_odd"):1},
 "dag_dup.sa": {("mid","leaf"):3, ("top","mid"):2, ("top","leaf"):2,
                ("main","top"):2},
 "cycle3_dup.sa": {("fa","fb"):2, ("fb","fc"):2, ("fc","fa"):2,
                   ("main","fa"):2},
}
def mem_avail_kb():
    for line in open("/proc/meminfo"):
        if line.startswith("MemAvailable:"):
            return int(line.split()[1])
    return 0
def probe_edges(path):
    caller, edges = None, collections.Counter()
    for line in open(path):
        m = re.match(r"@(?:export |ffi_wrapper )?(\w+)\(", line)
        if m: caller = m.group(1); continue
        for callee in re.findall(r"call @(\w+)\(", line):
            edges[(caller, callee)] += 1
    return dict(edges)
def self_check():
    ok = True
    print(f"units={len(UNITS)}")
    for u in UNITS:
        p = pathlib.Path(u); exists = p.is_file()
        print(f"  {'OK ' if exists else 'MISS'} {p.name} {p.stat().st_size if exists else '-'}")
        ok &= exists
    ok &= len(UNITS) == 8
    for name, exp in EXPECTED.items():
        got = probe_edges(W / "probes" / name)
        match = got == exp
        print(f"  probe {name}: edges={got} {'OK' if match else 'MISMATCH exp='+str(exp)}")
        ok &= match
    r = subprocess.run([sys.executable, str(W / "md5gate38a.py"), "--self-test"],
                       capture_output=True, text=True)
    print(" ", r.stdout.strip().splitlines()[-1] if r.stdout else r.stderr)
    ok &= r.returncode == 0
    print(f"MemAvailable={mem_avail_kb()}kB gate4GB={'PASS' if mem_avail_kb()>=4194304 else 'WAIT'}")
    print("SELF-CHECK", "PASS" if ok else "FAIL")
    return 0 if ok else 1
def run_arm(label, exe, rnd):
    out = W / "runs" / f"{label}-r{rnd}.out"
    if out.exists(): shutil.rmtree(out)
    out.mkdir(parents=True)
    env = {k: v for k, v in os.environ.items()
           if k not in ("OCAMLRUNPARAM", "SLA_GC_MINOR_WORDS")}
    env["SA_TIMING"] = "1"
    with open(W / "runs" / f"{label}-r{rnd}.log", "w") as log:
        for u in UNITS:
            r = subprocess.run([exe, "build-sla", "--cold", "--object",
                                "--emit-obj", "--jobs", "1", "--timing",
                                "--out-dir", str(out), u],
                               env=env, stdout=log, stderr=subprocess.STDOUT,
                               timeout=300)
            assert r.returncode == 0, (label, rnd, u, r.returncode)
    print(label, rnd, "ok", flush=True)
def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--self-check", action="store_true")
    ap.add_argument("--plan", action="store_true")
    ap.add_argument("--run", action="store_true")
    ap.add_argument("--baseline"); ap.add_argument("--candidate")
    ap.add_argument("--rounds", type=int, default=12)
    a = ap.parse_args()
    if a.self_check or not (a.plan or a.run):
        return self_check()
    assert a.baseline and a.candidate, "need --baseline and --candidate"
    print(f"plan: 8 units x {a.rounds} rounds interleaved, jobs1, "
          f"baseline={a.baseline} candidate={a.candidate}")
    for u in UNITS: print(" ", u)
    if a.plan: return 0
    if mem_avail_kb() < 4194304:
        print(f"REFUSE run: MemAvailable={mem_avail_kb()}kB <4GB"); return 1
    (W / "runs").mkdir(exist_ok=True)
    arms = {"baseline": a.baseline, "candidate": a.candidate}
    for rnd in range(1, a.rounds + 1):
        order = ["baseline", "candidate"] if rnd % 2 else ["candidate", "baseline"]
        for label in order: run_arm(label, arms[label], rnd)
    for rnd in (1, 6, 12):
        if rnd <= a.rounds:
            r = subprocess.run([sys.executable, str(W / "md5gate38a.py"),
                                str(W / f"runs/baseline-r{rnd}.out"),
                                str(W / f"runs/candidate-r{rnd}.out")])
            assert r.returncode == 0, f"md5 gate r{rnd} failed: stop, revert 38a"
    print("ALL DONE + MD5 GATE PASS")
    return 0
if __name__ == "__main__":
    sys.exit(main())
