#!/usr/bin/env python3
"""cold38a .o md5 gate: compare two output dirs by relative path.
Usage: md5gate38a.py <baseline.out> <candidate.out> [--ext .o]
       md5gate38a.py --self-test   (synthetic dirs, no build)
Exit 0 iff same relative file set (default *.o) and every md5 equal.
Missing/extra/unequal/empty-set all fail (exit 1)."""
import hashlib, pathlib, sys, tempfile

def manifest(root, ext):
    root = pathlib.Path(root)
    out = {}
    for p in sorted(root.rglob("*" + ext)):
        if p.is_file():
            out[str(p.relative_to(root))] = hashlib.md5(p.read_bytes()).hexdigest()
    return out

def gate(a, b, ext=".o"):
    ma, mb = manifest(a, ext), manifest(b, ext)
    if not ma or not mb:
        print(f"MD5GATE FAIL empty set baseline={len(ma)} candidate={len(mb)}")
        return 1
    bad = []
    for k in sorted(set(ma) | set(mb)):
        if ma.get(k) != mb.get(k):
            bad.append((k, ma.get(k), mb.get(k)))
    if bad:
        for k, x, y in bad:
            print(f"MD5GATE DIFF {k} baseline={x} candidate={y}")
        print(f"MD5GATE FAIL {len(bad)}/{len(set(ma)|set(mb))}")
        return 1
    print(f"MD5GATE PASS {len(ma)}/{len(ma)} ext={ext}")
    for k in sorted(ma):
        print(f"  {ma[k]}  {k}")
    return 0

def self_test():
    with tempfile.TemporaryDirectory() as d:
        d = pathlib.Path(d)
        for arm in ("a", "b"):
            (d / arm / "sub").mkdir(parents=True)
            (d / arm / "x.o").write_bytes(b"same-x")
            (d / arm / "sub" / "y.o").write_bytes(b"same-y")
            (d / arm / "ignore.txt").write_bytes(arm.encode())
        assert gate(d / "a", d / "b") == 0, "equal dirs must pass"
        (d / "b" / "x.o").write_bytes(b"diff")
        assert gate(d / "a", d / "b") == 1, "diff must fail"
        (d / "b" / "x.o").write_bytes(b"same-x")
        (d / "b" / "extra.o").write_bytes(b"e")
        assert gate(d / "a", d / "b") == 1, "extra must fail"
        (d / "b" / "extra.o").unlink(); (d / "b" / "sub" / "y.o").unlink()
        assert gate(d / "a", d / "b") == 1, "missing must fail"
        (d / "c").mkdir()
        assert gate(d / "a", d / "c") == 1, "empty must fail"
    print("MD5GATE SELF-TEST PASS")
    return 0

if __name__ == "__main__":
    args = sys.argv[1:]
    if args == ["--self-test"]:
        sys.exit(self_test())
    ext = ".o"
    if "--ext" in args:
        i = args.index("--ext"); ext = args[i + 1]; del args[i:i + 2]
    if len(args) != 2:
        print(__doc__); sys.exit(2)
    sys.exit(gate(args[0], args[1], ext))
