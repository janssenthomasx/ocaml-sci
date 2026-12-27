#!/usr/bin/env python3
"""Static self-check for rollback-md5-table.json (no build, no compiler run).

Usage: check_rollback_md5_table.py [--repo-root DIR]
Validates table completeness/consistency; with --repo-root also checks that
every probe path named in the table exists under that root.
"""
import json, os, sys

HERE = os.path.dirname(os.path.abspath(__file__))

def main():
    root = None
    if "--repo-root" in sys.argv:
        root = sys.argv[sys.argv.index("--repo-root") + 1]
    with open(os.path.join(HERE, "rollback-md5-table.json")) as f:
        t = json.load(f)
    errs = []
    if t.get("schema") != 1:
        errs.append("schema != 1")
    c = t["common"]
    if len(c["subset8"]) != 8 or len(set(c["subset8"])) != 8:
        errs.append("subset8 must be 8 unique units")
    if c["preflight"]["mem_available_kb_min"] != 4194304:
        errs.append("memory gate must be 4194304kB (4GB)")
    ids = [x["id"] for x in t["cuts"]]
    if ids != ["38a", "38b", "38c", "38d", "38e"]:
        errs.append(f"cut order {ids} != 38a..38e")
    want_probes = {"38a": 4, "38b": 5, "38c": 0, "38d": 0, "38e": 3}
    for cut in t["cuts"]:
        if len(cut["probes"]) != want_probes[cut["id"]]:
            errs.append(f"{cut['id']} probe count {len(cut['probes'])}")
        if not cut["rollback_triggers"]:
            errs.append(f"{cut['id']} has no rollback triggers")
        if not cut["env_tiers"]:
            errs.append(f"{cut['id']} has no env tiers")
        if root:
            for p in cut["probes"]:
                if not os.path.isfile(os.path.join(root, p)):
                    errs.append(f"missing probe {p}")
    by_id = {x["id"]: x for x in t["cuts"]}
    if by_id["38c"]["env_tiers"] != ["default", "SA_SLOT_SHARE=1", "SA_NO_REGALLOC=1"]:
        errs.append("38c must have 3 env tiers")
    if "rollback" not in by_id["38e"]["neutral_timing"]:
        errs.append("38e neutral timing must rollback")
    if errs:
        print("FAIL"); [print(" -", e) for e in errs]; return 1
    print(f"PASS rollback-md5-table: 5 cuts, subset8=8, probes "
          f"{sum(len(x['probes']) for x in t['cuts'])}, "
          f"repo-root={'checked' if root else 'skipped'}")
    return 0

if __name__ == "__main__":
    sys.exit(main())
