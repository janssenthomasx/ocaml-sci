#!/usr/bin/env python3
"""Check Rattle module diagnostics and native/compat mode isolation."""
import pathlib
import subprocess
import tempfile

ROOT = pathlib.Path(__file__).resolve().parents[1]
COMPILER = ROOT / "_build/default/bin/main.exe"


def main():
    failures = total = 0
    with tempfile.TemporaryDirectory(prefix="sla-diagnostic-audit-") as directory:
        directory = pathlib.Path(directory)
        root = directory / "main.rt"
        module = directory / "part.rt"
        root.write_text("mod part; fn main() -> i32 { return 42; }\n", encoding="utf-8")
        module.write_text("pub fn bad() -> i32 { return absent; }\n", encoding="utf-8")
        result = subprocess.run([str(COMPILER), "build", str(root), "--cold",
                                 "-o", str(directory / "module")],
                                capture_output=True, text=True, encoding="utf-8", timeout=30)
        total += 1
        ok = (result.returncode > 0 and f"{module}:1:30: undefined variable 'absent'" in result.stderr
              and not (directory / "module").exists())
        failures += not ok
        print(f"{'PASS' if ok else 'FAIL'} module error source: {result.stderr.strip()}")
        # Same bodies, only the directive differs. Test gates in both
        # directions, plus boundaries that compatibility must not relax.
        pairs = [
            ("str-borrow", "fn take(w: &str) -> i32 { if str_eq(w, \"hello\") { 42 } else { 1 } } "
             "fn main() -> i32 { let s = \"hello\"; return take(&s); }",
             "ref argument passed to plain parameter", None),
            ("str-owned-borrow", "fn take(w: String) -> i32 { return 42; } "
             "fn main() -> i32 { let s = \"hello\"; return take(&s); }",
             "ref argument passed to plain parameter", "ref argument passed to plain parameter"),
            ("smoke", "fn main() -> i32 { let x = 42; return x; }", None, None),
            ("clear", "fn main() -> i32 { let mut v: Vec<i32> = Vec::new(); "
             "v.push(1); v.clear(); if v.len() != 0 { return 1; } "
             "v.push(42); return v[0]; }", "Vec has no method 'clear'", None),
            ("clear-arity", "fn main() -> i32 { let mut v: Vec<i32> = Vec::new(); "
             "v.clear(1); return 42; }", "Vec has no method 'clear'", "Vec.clear takes no arguments"),
            ("let-map", "fn main() -> i32 { let x = 40; x = x + 2; return x; }",
             None, "cannot assign to immutable binding 'x'"),
            ("let-mut", "fn main() -> i32 { let mut x = 40; x = x + 2; return x; }", None, None),
            ("const", "fn main() -> i32 { const x = 40; x = 42; return x; }",
             "cannot assign to immutable binding 'x'", "cannot assign to immutable binding 'x'"),
            ("mut-return", "fn bad(x: &mut i32) -> &mut i32 { return x; } "
             "fn main() -> i32 { return 42; }", "&mut return values are frozen", "&mut return values are frozen"),
        ]
        for case, body, native_error, compat_error in pairs:
            for mode, prefix, diagnostic in (("native", "", native_error),
                                             ("compat", "@rattle_compat;\n", compat_error)):
                total += 1
                source = directory / f"{case}-{mode}.sla"
                source.write_text(prefix + body + "\n", encoding="utf-8")
                output = directory / f"{case}-{mode}"
                result = subprocess.run([str(COMPILER), "build", str(source), "--cold", "-o", str(output)],
                                        capture_output=True, text=True, encoding="utf-8", timeout=30)
                if diagnostic:
                    ok = result.returncode > 0 and diagnostic in result.stderr and not output.exists()
                    evidence = f"compile={result.returncode}, diagnostic={diagnostic!r}"
                else:
                    run = (subprocess.run([str(output)], capture_output=True, timeout=10)
                           if result.returncode == 0 else None)
                    ok = run is not None and run.returncode == 42 and run.stdout == b"" and run.stderr == b""
                    evidence = f"native={run.returncode if run else None}"
                failures += not ok
                print(f"{'PASS' if ok else 'FAIL'} {case}/{mode} {evidence}", flush=True)
                if not ok:
                    print(result.stderr[-4000:], flush=True)
    print(f"{total - failures} passed; {failures} failed")
    return int(failures != 0)


if __name__ == "__main__":
    raise SystemExit(main())
