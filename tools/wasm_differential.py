#!/usr/bin/env python3
"""Full-corpus sa-wasm differential harness.

Every @main program in the sci corpus is run three ways
with the same `sa` binary: interpreter (`sa run`, the
semantic baseline), `sa build-wasm`, then the emitted
wasm under Node through its generated glue default host
(cap_fs/cap_net/cap_host granted).  Wasm stdout/main-rc
are compared verbatim against the interpreter.

Verdicts:
  match          stdout + rc identical (fallible main
                 multi-value normalized status!=0?status:value)
  both-trap      wasm trapped and interp rc was nonzero
  DIFF           stdout/rc disagree (listed in detail)
  build-fail     build-wasm rejected (frontend expected-
                 rejection demos land here; listed)
  link-fail      wasm instantiation/link error
  wasm-trap-only wasm trapped but interp exited 0
  wasm-timeout   per-item Node timeout (killed)
  not-run        runner produced no row

Special cases, disclosed not hidden:
  - 302_http_server demos get a seeded httpServerRequests
    queue and must print "ok" rc 0 (interp has no socket).
  - interp-timeout programs count match iff wasm rc == 0.

History: cluster 11 first ran this shape (1708/1708
print-only comparable); cluster 15/19 widened to the
full corpus via the glue default host (1936 programs,
1930 build-ok, 1928 match / 2 known DIFF = the two
181_file_descriptor_raii copies, interp fd_read stub
returns 3 vs real /dev/null 0).  This tool is that
harness, generalized out of the evidence directory so
any head can be re-run for review.

Paths are parameters, not baked in (BEAR review,
cluster 54): --corpus / --exe / --out, or the
SA_DIFF_CORPUS / SA_DIFF_EXE environment variables;
defaults are derived from this file's location (the
repo's own _build exe, a sibling sci-corpus checkout),
never a home-directory literal.  Every summary pins
backend_head + corpus_head (git rev-parse, or
--backend-head / --corpus-version overrides for a
non-git tree) so a reading names exactly what ran.
Temporary names are unique per run (mkdtemp run dir,
per-item build dirs, per-item batch files), so
concurrent runs and the shared sa-authfs.mjs chunk
name cannot collide.  run_batch enforces a per-item
timeout (--item-timeout): each program runs in its
own Node process, killed and counted wasm-timeout
instead of stalling a whole chunk.  match and
both-trap are counted separately (exact match /
seeded-302 / interp-timeout subcounts too), never
merged into one headline.  sa_print_bytes output is
accumulated as bytes and decoded once at the end, so
a multi-byte UTF-8 sequence split across print calls
cannot corrupt.

Examples:
  dune build bin/main.exe
  python3 tools/wasm_differential.py \
      --corpus /path/to/sci-corpus \
      --out /path/to/evidence/diff-latest \
      --tag latest
  # reuse a previous interp baseline:
  python3 tools/wasm_differential.py --scan scan.json ...
"""
import argparse
import collections
import glob
import json
import os
import subprocess
import sys
import tempfile
import time
from concurrent.futures import ThreadPoolExecutor

RUNNER = r"""
import fs from 'fs';
const list=JSON.parse(fs.readFileSync(process.argv[2],'utf8'));
for(const item of list){
  const chunks=[]; let api=null;
  const out=()=>{let n=0;for(const c of chunks)n+=c.length;
    const all=new Uint8Array(n);let o=0;
    for(const c of chunks){all.set(c,o);o+=c.length;}
    return new TextDecoder().decode(all);};
  try{
    const glue=await import(item.wasm+'.glue.mjs');
    const host={sa_print_bytes:(p,l)=>{const b=new Uint8Array(api.instance.exports.memory.buffer,Number(p),Number(l));chunks.push(b.slice());}};
    const opts=item.seeded?{httpServerRequests:[{path:'/stream',headers:{'Content-Type':'text/plain'},body:''}]}:{};
    api=await glue.instantiateSaWasm(fs.readFileSync(item.wasm),host,['cap_fs','cap_net','cap_host'],opts);
    try{let rc=api.instance.exports.main();
      if(Array.isArray(rc)) rc=Number(rc[0])!==0?Number(rc[0]):Number(rc[1]);
      console.log(JSON.stringify({i:item.i,stdout:out(),rc:Number(rc)}));}
    catch(e){console.log(JSON.stringify({i:item.i,stdout:out(),trap:String(e&&e.message||e),
      exn_flag:api.instance.exports.sa_exn_flag?Number(api.instance.exports.sa_exn_flag.value):null}));}
  }catch(e){console.log(JSON.stringify({i:item.i,stdout:out(),link_error:String(e&&e.message||e)}));}
}
"""


REPO = os.path.dirname(os.path.dirname(
    os.path.abspath(__file__)))


def git_head(path):
    try:
        r = subprocess.run(["git", "-C", path, "rev-parse",
                            "HEAD"], capture_output=True,
                           text=True, timeout=10)
        return r.stdout.strip() if r.returncode == 0 else None
    except Exception:
        return None


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--corpus", default=os.environ.get(
        "SA_DIFF_CORPUS",
        os.path.join(os.path.dirname(REPO), "sci-corpus")))
    ap.add_argument("--exe", default=os.environ.get(
        "SA_DIFF_EXE", os.path.join(
            REPO, "_build", "default", "bin", "main.exe")))
    ap.add_argument("--backend-head", default=None,
                    help="pin backend version (default: "
                    "git rev-parse of this repo)")
    ap.add_argument("--corpus-version", default=None,
                    help="pin corpus version (default: "
                    "git rev-parse of --corpus)")
    ap.add_argument("--out", required=True,
                    help="evidence output directory")
    ap.add_argument("--tag", default="latest")
    ap.add_argument("--scan", default=None,
                    help="reuse interp baseline scan.json")
    ap.add_argument("--jobs", type=int, default=4)
    ap.add_argument("--interp-timeout", type=int, default=5)
    ap.add_argument("--build-timeout", type=int, default=60)
    ap.add_argument("--item-timeout", type=float, default=10,
                    help="per-program Node timeout seconds")
    args = ap.parse_args()
    backend_head = args.backend_head or git_head(REPO)
    corpus_head = (args.corpus_version
                   or git_head(args.corpus))
    print("backend_head", backend_head,
          "corpus_head", corpus_head, flush=True)

    os.makedirs(args.out, exist_ok=True)
    run_dir = tempfile.mkdtemp(
        prefix="diff_" + args.tag + "_", dir=args.out)
    wdir = os.path.join(run_dir, "wasm")
    os.makedirs(wdir)
    env = dict(os.environ, SA_STD_PATH=args.corpus,
               TMPDIR=os.path.join(run_dir, "tmp"))
    os.makedirs(env["TMPDIR"])
    print("run_dir", run_dir, flush=True)

    if args.scan:
        scan = json.load(open(args.scan))
        print("scan reused:", len(scan), "programs", flush=True)
    else:
        files = []
        for f in glob.glob(os.path.join(args.corpus, "**", "*.sa"),
                           recursive=True):
            try:
                s = open(f, errors="ignore").read()
            except OSError:
                continue
            if "@main" in s:
                files.append(f)
        files.sort()
        print("main files", len(files), flush=True)

        def interp(f):
            r = {"file": f}
            try:
                ip = subprocess.run([args.exe, "run", f],
                                    capture_output=True, text=True,
                                    timeout=args.interp_timeout,
                                    env=env)
                r["interp_rc"] = ip.returncode
                r["interp_out"] = ip.stdout
                r["interp_err"] = ip.stderr.strip()[-160:]
            except subprocess.TimeoutExpired:
                r["interp_rc"] = "timeout"
            return r

        with ThreadPoolExecutor(max(args.jobs, 6)) as ex:
            scan = list(ex.map(interp, files))
        json.dump(scan, open(os.path.join(
            args.out, "corpus_scan.json"), "w"), indent=1)
        print("interp baseline done", flush=True)

    def build(i_r):
        i, r = i_r
        idir = os.path.join(wdir, str(i))
        os.makedirs(idir, exist_ok=True)
        wp = os.path.join(idir, f"{i}.wasm")
        try:
            bp = subprocess.run([args.exe, "build-wasm", r["file"],
                                 "-o", wp], capture_output=True,
                                text=True,
                                timeout=args.build_timeout, env=env)
            glue = wp + ".glue.mjs"
            chunk = os.path.join(idir, "sa-authfs.mjs")
            return (i, bp.returncode, bp.stderr.strip()[-300:],
                    os.path.getsize(wp) if bp.returncode == 0 else 0,
                    os.path.getsize(glue)
                    if bp.returncode == 0 and os.path.exists(glue)
                    else 0,
                    os.path.getsize(chunk)
                    if bp.returncode == 0 and os.path.exists(chunk)
                    else 0)
        except subprocess.TimeoutExpired:
            return i, "timeout", "", 0, 0, 0

    with ThreadPoolExecutor(args.jobs) as ex:
        builds = {i: (rc, err, sz, gsz, csz)
                  for i, rc, err, sz, gsz, csz
                  in ex.map(build, enumerate(scan))}
    print("builds done", flush=True)

    runner_path = os.path.join(run_dir, "run_full.mjs")
    open(runner_path, "w").write(RUNNER)
    items = [{"i": i,
              "wasm": os.path.join(wdir, str(i),
                                   f"{i}.wasm"),
              "seeded": "302_http_server" in scan[i]["file"]}
             for i in range(len(scan)) if builds[i][0] == 0]

    def run_one(item):
        fd, batch = tempfile.mkstemp(
            prefix="batch_", suffix=".json", dir=run_dir)
        try:
            with os.fdopen(fd, "w") as fh:
                json.dump([item], fh)
            try:
                np = subprocess.run(
                    ["node", runner_path, batch],
                    capture_output=True, text=True,
                    timeout=args.item_timeout)
            except subprocess.TimeoutExpired as e:
                return {"i": item["i"], "stdout": "",
                        "wasm_timeout": args.item_timeout,
                        "partial_stdout_lines": len(
                            (e.stdout or b"").decode(
                                errors="replace")
                            .splitlines())}
            for line in np.stdout.splitlines():
                try:
                    d = json.loads(line)
                    if d.get("i") == item["i"]:
                        return d
                except Exception:
                    continue
            return {"i": item["i"], "stdout": "",
                    "link_error": "runner produced no row: "
                    + (np.stderr or "")[-200:]}
        finally:
            try:
                os.unlink(batch)
            except OSError:
                pass

    with ThreadPoolExecutor(max(args.jobs, 1)) as ex:
        wasm = {d["i"]: d for d in ex.map(run_one, items)}
    print("ran", len(items), "/", len(items), flush=True)

    rows = []
    for i, r in enumerate(scan):
        rc, err, sz, gsz, csz = builds[i]
        w = wasm.get(i)
        detail = None
        if rc != 0:
            verdict = "build-fail"
        elif w is None:
            verdict = "not-run"
        elif "wasm_timeout" in w:
            verdict = "wasm-timeout"
        elif "302_http_server" in r["file"]:
            verdict = ("match" if w.get("stdout") == "ok\n"
                       and w.get("rc") == 0 else "DIFF")
            detail = "seeded-302"
        elif "trap" in w:
            verdict = ("both-trap" if r.get("interp_rc")
                       not in (0, "timeout", None)
                       else "wasm-trap-only")
        elif "link_error" in w:
            verdict = "link-fail"
        elif r.get("interp_rc") == "timeout":
            verdict = "match" if w.get("rc") == 0 else "DIFF"
            detail = "interp-timeout"
        elif (r.get("interp_out") == w.get("stdout")
              and r.get("interp_rc") == w.get("rc")):
            verdict = "match"
            detail = "exact"
        else:
            verdict = "DIFF"
        rows.append({"i": i, "file": r["file"], "build_rc": rc,
                     "build_err": err, "wasm_bytes": sz,
                     "glue_bytes": gsz, "chunk_bytes": csz,
                     "interp_rc": r.get("interp_rc"),
                     "interp_out": r.get("interp_out"),
                     "wasm": w, "verdict": verdict,
                     "verdict_detail": detail})

    out_json = os.path.join(args.out, f"full_{args.tag}.json")
    json.dump(rows, open(out_json, "w"), indent=1)
    counts = collections.Counter(x["verdict"] for x in rows)
    details = collections.Counter(
        x["verdict_detail"] for x in rows
        if x["verdict"] == "match")
    summary = {
        "tag": args.tag, "total": len(rows),
        "backend_head": backend_head,
        "corpus_head": corpus_head,
        "corpus": os.path.abspath(args.corpus),
        "exe": os.path.abspath(args.exe),
        "run_dir": run_dir,
        "item_timeout": args.item_timeout,
        "generated_at": time.strftime(
            "%Y-%m-%dT%H:%M:%S%z"),
        "counts": dict(counts),
        "match_count": counts.get("match", 0),
        "both_trap_count": counts.get("both-trap", 0),
        "match_detail": dict(details),
        "wasm_bytes_total": sum(x["wasm_bytes"] for x in rows),
        "glue_bytes_total": sum(x["glue_bytes"] for x in rows),
        "diff_files": [x["file"] for x in rows
                       if x["verdict"] == "DIFF"],
        "build_fail_files": [x["file"] for x in rows
                             if x["verdict"] == "build-fail"],
    }
    json.dump(summary, open(os.path.join(
        args.out, f"summary_{args.tag}.json"), "w"), indent=1)
    print(counts, "total", len(rows))
    print("match", counts.get("match", 0),
          dict(details), "both-trap",
          counts.get("both-trap", 0),
          "backend_head", backend_head,
          "corpus_head", corpus_head)
    print("wasm_bytes_total", summary["wasm_bytes_total"],
          "glue_bytes_total", summary["glue_bytes_total"])
    for x in rows:
        if x["verdict"] not in ("match", "both-trap", "build-fail"):
            print(x["verdict"], x["file"], x["wasm"],
                  "interp", x["interp_rc"],
                  repr(x["interp_out"])[:80])
    for x in rows:
        if x["verdict"] == "build-fail":
            print("build-fail", x["file"], x["build_err"][-120:])
    print("detail", out_json)
    bad = sum(counts[k] for k in
              ("link-fail", "wasm-trap-only", "not-run",
               "wasm-timeout"))
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
