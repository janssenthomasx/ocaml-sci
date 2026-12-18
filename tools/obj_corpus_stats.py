#!/usr/bin/env python3
"""Corpus statistics for the direct-.o (ELF) prototype assessment.

Usage: obj_corpus_stats.py file.s [file.s ...]
       obj_corpus_stats.py --dir DIR   (all *.s under DIR)

Reports per-corpus mnemonic / directive histograms and, crucially,
per-unit coverage: fallback in a direct encoder is whole-unit, so
the unit count containing each mnemonic matters more than line
frequency.  Read-only; never invokes as/ld.
"""
import collections
import os
import re
import sys

# A label may share its line with a directive or instruction
# (e.g. "sa_argc: .quad 0"); strip label prefixes and classify
# whatever remains, instead of counting the label as a mnemonic.
LABEL = re.compile(r"^(?:[A-Za-z_.$][\w.$@]*|\d+):\s*")
PREFIXES = {"lock", "rep", "repe", "repne"}


def scan(path):
    mnemonics = collections.Counter()
    directives = collections.Counter()
    lines = 0
    with open(path, encoding="utf-8", errors="replace") as fh:
        for raw in fh:
            line = raw.strip()
            while True:
                stripped = LABEL.sub("", line, count=1)
                if stripped == line:
                    break
                line = stripped
            if not line or line.startswith("#"):
                continue
            lines += 1
            head = line.split(None, 1)[0]
            if head.startswith("."):
                directives[head] += 1
                continue
            if head in PREFIXES:
                rest = line.split(None, 2)
                head = head + " " + (rest[1] if len(rest) > 1 else "?")
            mnemonics[head] += 1
    return lines, mnemonics, directives


def main(argv):
    paths = []
    if len(argv) >= 2 and argv[0] == "--dir":
        for root, _dirs, files in os.walk(argv[1]):
            paths += [os.path.join(root, f) for f in files if f.endswith(".s")]
        paths.sort()
    else:
        paths = argv
    if not paths:
        print(__doc__)
        return 2
    total_lines = 0
    total_bytes = 0
    mn_total = collections.Counter()
    mn_units = collections.Counter()
    dir_total = collections.Counter()
    for path in paths:
        lines, mn, dr = scan(path)
        total_lines += lines
        total_bytes += os.path.getsize(path)
        mn_total.update(mn)
        dir_total.update(dr)
        for head in mn:
            mn_units[head] += 1
    print(f"units={len(paths)} lines={total_lines} bytes={total_bytes} "
          f"distinct_mnemonics={len(mn_total)}")
    print("mnemonic            lines   units")
    for head, count in mn_total.most_common():
        print(f"{head:<20}{count:>7}{mn_units[head]:>8}")
    print("directives:", dict(dir_total.most_common()))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
