#!/usr/bin/env python3
"""Small SLA multi-unit ABI regressions; full suites belong in GHA."""
import argparse
import pathlib
import subprocess
import tempfile

ROOT = pathlib.Path(__file__).resolve().parents[1]


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--compiler", type=pathlib.Path,
                        default=ROOT / "_build/default/bin/main.exe")
    compiler = str(parser.parse_args().compiler.resolve())
    failed = total = 0
    with tempfile.TemporaryDirectory(prefix="sla-link-audit-") as directory:
        directory = pathlib.Path(directory)
        a, b, entry = [directory / name for name in ("a.sla", "b.sla", "main.sla")]
        for spelling in ("extern fn", "@no_mangle fn"):
            a.write_text(f"{spelling} same() -> i32 {{ return 10; }}\n", encoding="utf-8")
            b.write_text(f"{spelling} same() -> i32 {{ return 32; }}\n", encoding="utf-8")
            entry.write_text("extern fn same() -> i32;\nfn main() -> i32 { return same(); }\n",
                             encoding="utf-8")
            # Protocol fixture checks the frontend gate only; the real
            # BEAR framed backend is not bundled in this repository.
            modes = [(1, []), (2, []), (1, ["--debug"]),
                     (1, ["--framed", "--framed-backend",
                          str(ROOT / "tools/slafix_framed_fixture.py")])]
            for jobs, flags in modes:
                for units in ([a, b, entry], [b, a, entry]):
                    total += 1
                    output = directory / "rejected"
                    result = subprocess.run(
                        [compiler, "build", *map(str, units), "--cold", "--jobs", str(jobs),
                         *flags, "-o", str(output)], capture_output=True,
                        text=True, encoding="utf-8", timeout=60)
                    ok = (result.returncode > 0 and not output.exists()
                          and "duplicate SLA public definition 'same'" in result.stderr
                          and str(a) in result.stderr and str(b) in result.stderr)
                    failed += not ok
                    print(f"{'PASS' if ok else 'FAIL'} duplicate {spelling} jobs={jobs} "
                          f"flags={flags} first={units[0].name} compile={result.returncode}", flush=True)
                    if not ok:
                        print(result.stderr[-4000:], flush=True)
                        if output.exists():
                            output.unlink()
        a.write_text("fn helper() -> i32 { return 10; }\n"
                     "extern fn left() -> i32 { return helper(); }\n", encoding="utf-8")
        b.write_text("fn helper() -> i32 { return 32; }\n"
                     "extern fn right() -> i32 { return helper(); }\n", encoding="utf-8")
        entry.write_text("extern fn left() -> i32; extern fn right() -> i32;\n"
                         "fn main() -> i32 { return left() + right(); }\n", encoding="utf-8")
        for jobs in (1, 2):
            total += 1
            output = directory / f"helpers{jobs}"
            result = subprocess.run(
                [compiler, "build", str(a), str(b), str(entry), "--cold", "--jobs", str(jobs),
                 "-o", str(output)], capture_output=True, text=True, encoding="utf-8", timeout=60)
            run = (subprocess.run([str(output)], capture_output=True, text=True,
                                  encoding="utf-8", timeout=10)
                   if result.returncode == 0 else None)
            ok = (run is not None and run.returncode == 42
                  and run.stdout == "" and run.stderr == "")
            failed += not ok
            print(f"{'PASS' if ok else 'FAIL'} local helpers jobs={jobs} "
                  f"compile={result.returncode} native={run.returncode if run else None}", flush=True)
            if not ok:
                print(result.stderr[-4000:], flush=True)
        # Metadata exceeds minimum Linux pipe capacity; no deadlock or
        # loss of the final duplicate. Still only three small units.
        names = [f"export_{i:03d}_" + "x" * 96 for i in range(160)]
        a.write_text("".join(f"extern fn {name}() -> i32 {{ return 1; }}\n" for name in names),
                     encoding="utf-8")
        entry.write_text("fn main() -> i32 { return 42; }\n", encoding="utf-8")
        for duplicate in (False, True):
            total += 1
            b.write_text(f"extern fn {names[-1] if duplicate else 'other'}() -> i32 {{ return 2; }}\n",
                         encoding="utf-8")
            output = directory / f"large-report-{duplicate}"
            result = subprocess.run(
                [compiler, "build", str(a), str(b), str(entry), "--cold", "--jobs", "2",
                 "-o", str(output)], capture_output=True, text=True, encoding="utf-8", timeout=60)
            if duplicate:
                ok = (result.returncode > 0 and not output.exists()
                      and f"duplicate SLA public definition '{names[-1]}'" in result.stderr)
            else:
                run = (subprocess.run([str(output)], capture_output=True, timeout=10)
                       if result.returncode == 0 else None)
                ok = run is not None and run.returncode == 42 and run.stdout == b"" and run.stderr == b""
            failed += not ok
            print(f"{'PASS' if ok else 'FAIL'} large export report duplicate={duplicate} "
                  f"compile={result.returncode}", flush=True)
            if not ok:
                print(result.stderr[-4000:], flush=True)
    print(f"{total - failed} passed; {failed} failed", flush=True)
    return int(failed != 0)


if __name__ == "__main__":
    raise SystemExit(main())
