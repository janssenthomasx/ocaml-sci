#!/usr/bin/env python3
"""Native backend diagnosis, deliberately separate from passing SLA regressions.

Does not change the SA compiler. Exit 1 until both native paths return 42.
"""
import argparse
import os
import pathlib
import subprocess
import tempfile

ROOT = pathlib.Path(__file__).resolve().parents[1]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--compiler", type=pathlib.Path,
                        default=ROOT / "_build/default/bin/main.exe")
    parser.add_argument("--timeout", type=float, default=2)
    args = parser.parse_args()
    compiler = str(args.compiler.resolve())
    source = ROOT / "test/slafix/sa_heap_pressure_probe.sa"
    env = dict(os.environ, SA_HEAP_MB="4")
    failed = 0

    def command(argv):
        result = subprocess.run(argv, capture_output=True, text=True,
                                env=env, timeout=30)
        if result.returncode:
            raise RuntimeError(f"{argv[0]} exit={result.returncode}: "
                               f"{result.stderr[-2000:]}")
        return result

    check = command([compiler, "check", str(source)])
    print(check.stdout.strip(), flush=True)
    temp_root = pathlib.Path("/tmp/opencode")
    with tempfile.TemporaryDirectory(prefix="slafix-heap-",
                                     dir=temp_root if temp_root.is_dir() else None) as directory:
        directory = pathlib.Path(directory)
        for mode in ("direct", "gnu-as"):
            obj = directory / (mode + ".o")
            binary = directory / mode
            if mode == "direct":
                command([compiler, "build-asm", str(source), "--emit-obj",
                         "-o", str(obj)])
            else:
                assembly = directory / "probe.s"
                command([compiler, "build-asm", str(source), "-o", str(assembly)])
                command(["as", "-o", str(obj), str(assembly)])
            command(["ld", "-o", str(binary), str(obj)])
            if mode == "direct":
                disassembly = command(["objdump", "-d", str(binary)]).stdout
                shifted = [line.strip() for line in disassembly.splitlines()
                           if "<sa_heap_mt+0x1>" in line]
                print(f"direct: sa_heap_mt+1 references={len(shifted)}", flush=True)
                if shifted:
                    print(shifted[0], flush=True)
            try:
                result = subprocess.run([str(binary)], capture_output=True,
                                        text=True, timeout=args.timeout)
                print(f"{mode}: native exit={result.returncode}, expected=42", flush=True)
                if result.stderr:
                    print(result.stderr[-2000:].strip(), flush=True)
                failed += result.returncode != 42 or result.stdout != ""
            except subprocess.TimeoutExpired:
                print(f"{mode}: TIMEOUT after {args.timeout:g}s", flush=True)
                failed += 1
    print(f"{2 - failed} passed; {failed} failed (backend probe)", flush=True)
    return int(failed != 0)


if __name__ == "__main__":
    raise SystemExit(main())
