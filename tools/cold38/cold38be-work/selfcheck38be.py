#!/usr/bin/env python3
"""cold38b-e probe static self-check (no compiler run)."""
import re, sys, pathlib, collections
P = pathlib.Path(__file__).parent / "probes"
EXPECTED_CALLS = {
 "dup_self.sa": {("count","count"):2,("main","count"):2},
 "mutual_dup.sa": {("is_even","is_odd"):2,("is_odd","is_even"):2,("main","is_even"):1,("main","is_odd"):1},
 "dag_dup.sa": {("mid","leaf"):3,("top","mid"):2,("top","leaf"):2,("main","top"):2},
 "cycle3_dup.sa": {("fa","fb"):2,("fb","fc"):2,("fc","fa"):2,("main","fa"):2},
 "dup_wide.sa": {("f1","leaf"):2,("f2","leaf"):2,("f3","leaf"):2,("f4","leaf"):2,
                 ("main","f1"):1,("main","f2"):1,("main","f3"):1,("main","f4"):1},
 "loop_back.sa": {("main","sumto"):1},
 "loop_nested.sa": {("main","grid"):1},
 "fwd_only.sa": {("main","pick"):2},
}
EXPECTED_BACK = {"loop_back.sa":1, "loop_nested.sa":2, "fwd_only.sa":0}
fail = 0
for name, exp in EXPECTED_CALLS.items():
    text = (P/name).read_text()
    caller, calls = None, collections.Counter()
    labels, back, dup_label = {}, 0, []
    for line in text.splitlines():
        m = re.match(r"@(\w+)\(", line)
        if m: caller, labels = m.group(1), {}
        m = re.match(r"(L_\w+):", line)
        if m:
            if m.group(1) in labels: dup_label.append(m.group(1))
            labels[m.group(1)] = True
        for callee in re.findall(r"call @(\w+)\(", line):
            calls[(caller, callee)] += 1
        for tgt in re.findall(r"(?:jmp|br \w+ ->) (L_\w+)", line) + \
                   re.findall(r"br \w+ -> L_\w+, (L_\w+)", line):
            if tgt in labels: back += 1
    ok = dict(calls) == exp and not dup_label
    if name in EXPECTED_BACK: ok = ok and back == EXPECTED_BACK[name]
    print(f"{name}: calls={'OK' if dict(calls)==exp else dict(calls)} back_edges={back} dup_labels={dup_label} {'PASS' if ok else 'FAIL'}")
    fail += 0 if ok else 1
# subset8 presence
sub = pathlib.Path(__file__).parent.parent / "cold38a-work/subset8.txt"
print("subset8.txt exists:", sub.exists())
print("SELFCHECK", "PASS" if fail == 0 and sub.exists() else "FAIL")
sys.exit(1 if fail else 0)
