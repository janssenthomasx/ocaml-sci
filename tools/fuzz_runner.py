#!/usr/bin/env python3
"""Deterministic mutation fuzzer for the ocaml-sci front end.

Mutates seed .sa files (byte flips, truncations, line dup/drop/swap,
token swaps) and runs `sa check` on each mutant.  A clean outcome is
exit 0 (verified) or exit 1 (trap diagnostic).  Anything else --
signal death, timeout, uncaught OCaml exception -- is a crash and is
saved under the output directory with its seed for reproduction.

Usage:
  python3 tools/fuzz_runner.py [--iters N] [--seed S] [--timeout SEC]
                               [--bin PATH] [--out DIR] [seed.sa ...]

Defaults: 200 iterations, seed 1, seeds from examples/*.sa.
Exit code 0 when no crash was found, 1 otherwise.
"""
import argparse
import os
import random
import subprocess
import sys
import tempfile

CRASH_MARKERS = ("Fatal error", "Stack overflow", "Uncaught exception",
                 "Raised at", "Segmentation")


def mutate(rng, data):
    data = bytearray(data)
    if not data:
        return bytes(data)
    for _ in range(rng.randint(1, 4)):
        op = rng.randrange(6)
        if op == 0:  # byte flip
            i = rng.randrange(len(data))
            data[i] = rng.randrange(256)
        elif op == 1:  # truncate
            data = data[: rng.randrange(len(data) + 1)]
            if not data:
                break
        elif op == 2:  # duplicate a line
            lines = bytes(data).split(b"\n")
            if lines:
                lines.insert(rng.randrange(len(lines) + 1),
                             rng.choice(lines))
                data = bytearray(b"\n".join(lines))
        elif op == 3:  # drop a line
            lines = bytes(data).split(b"\n")
            if len(lines) > 1:
                del lines[rng.randrange(len(lines))]
                data = bytearray(b"\n".join(lines))
        elif op == 4:  # swap two tokens
            toks = bytes(data).split(b" ")
            if len(toks) > 2:
                i, j = rng.randrange(len(toks)), rng.randrange(len(toks))
                toks[i], toks[j] = toks[j], toks[i]
                data = bytearray(b" ".join(toks))
        else:  # splice a chunk from elsewhere in the file
            if len(data) > 8:
                i = rng.randrange(len(data))
                j = rng.randrange(len(data))
                chunk = bytes(data[i:i + rng.randint(1, 64)])
                data[j:j] = chunk
    return bytes(data)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--iters", type=int, default=200)
    ap.add_argument("--seed", type=int, default=1)
    ap.add_argument("--timeout", type=float, default=10.0)
    ap.add_argument("--bin", default="_build/default/bin/main.exe")
    ap.add_argument("--out", default="fuzz-crashes")
    ap.add_argument("seeds", nargs="*")
    args = ap.parse_args()

    seed_paths = args.seeds or sorted(
        os.path.join("examples", f) for f in os.listdir("examples")
        if f.endswith(".sa"))
    seeds = []
    for p in seed_paths:
        with open(p, "rb") as fh:
            seeds.append((p, fh.read()))
    if not seeds:
        print("no seeds", file=sys.stderr)
        return 2

    rng = random.Random(args.seed)
    crashes = 0
    counts = {"ok": 0, "trap": 0, "crash": 0, "timeout": 0}
    with tempfile.TemporaryDirectory(prefix="ocaml_sci_fuzz_") as td:
        mutant = os.path.join(td, "mutant.sa")
        for it in range(args.iters):
            src_path, src = seeds[rng.randrange(len(seeds))]
            data = mutate(rng, src)
            with open(mutant, "wb") as fh:
                fh.write(data)
            try:
                r = subprocess.run(
                    [args.bin, "check", mutant],
                    capture_output=True, timeout=args.timeout)
                out = (r.stdout + r.stderr).decode("utf-8", "replace")
                if r.returncode == 0:
                    counts["ok"] += 1
                    continue
                if r.returncode == 1 and not any(
                        m in out for m in CRASH_MARKERS):
                    counts["trap"] += 1
                    continue
                kind = "crash rc=%d" % r.returncode
            except subprocess.TimeoutExpired:
                counts["timeout"] += 1
                kind = "timeout"
                out = ""
            crashes += 1
            counts["crash"] += 1 if kind.startswith("crash") else 0
            os.makedirs(args.out, exist_ok=True)
            name = os.path.join(
                args.out, "crash-seed%d-iter%d.sa" % (args.seed, it))
            with open(name, "wb") as fh:
                fh.write(data)
            print("%s iter=%d from=%s saved=%s\n%s"
                  % (kind, it, src_path, name, out[:500]))
    print("iters=%d ok=%d trap=%d crash=%d timeout=%d"
          % (args.iters, counts["ok"], counts["trap"],
             counts["crash"], counts["timeout"]))
    return 1 if crashes else 0


if __name__ == "__main__":
    sys.exit(main())
