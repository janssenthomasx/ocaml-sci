#!/bin/bash
# cold38 per-cut gate runner.
# Usage: cold38-exec.sh preflight
#        cold38-exec.sh gate <38a|38b|38c|38e> <baseline_exe> <candidate_exe>
# Edit step is manual one-cut (see RUNBOOK-cold38.md); this script enforces
# memory/toolchain gates and runs subset bisect + .o md5 gate, nonzero on
# any miss. Baseline/candidate are REQUIRED: run_subset38a.py --run asserts
# both, and its internal md5gate38a checks r1/r6/r12 .o dirs (r1 only when
# --rounds 1). Env tiers (38c/38d) are md5-only: 1 round, bytes not timing,
# runs/ moved aside per tier so tiers never overwrite each other.
set -u
cd "$(dirname "$0")"
avail=$(awk '/MemAvailable/{print $2}' /proc/meminfo)
preflight() {
  echo "MemAvailable=${avail}kB gate4GB=$([ "$avail" -ge 4194304 ] && echo GO || echo WAIT)"
  ocaml -version 2>&1 | head -1; echo "dune=$(dune --version 2>&1 | head -1)"
  [ "$avail" -ge 4194304 ] && ocaml -version >/dev/null 2>&1 && dune --version >/dev/null 2>&1
}
# run_tier <tag> <rounds> <baseline> <candidate> [ENV=val ...]
run_tier() {
  local tag="$1" rounds="$2" base="$3" cand="$4"; shift 4
  echo "== tier $tag rounds=$rounds env: $*"
  env "$@" python3 cold38a-work/run_subset38a.py --run \
    --baseline "$base" --candidate "$cand" --rounds "$rounds" || return 1
  # md5gate38bc real run on r1 dirs (run_subset already gates r1/r6/r12
  # internally; this is the bc copy, same bytes, explicit in the log)
  python3 cold38bc-work/md5gate38bc.py \
    cold38a-work/runs/baseline-r1.out cold38a-work/runs/candidate-r1.out || return 1
  rm -rf "cold38a-work/runs-$tag"
  mv cold38a-work/runs "cold38a-work/runs-$tag"
  echo "tier $tag PASS (dirs kept at cold38a-work/runs-$tag)"
}
case "${1:-}" in
  preflight) preflight ;;
  gate)
    cut="${2:-}"; base="${3:-}"; cand="${4:-}"
    case "$cut" in 38a|38b|38c|38e) ;; *) echo "unknown cut $cut"; exit 2 ;; esac
    if [ -z "$base" ] || [ -z "$cand" ]; then
      echo "usage: $0 gate $cut <baseline_exe> <candidate_exe>"; exit 2
    fi
    for exe in "$base" "$cand"; do
      [ -x "$exe" ] || { echo "not executable: $exe"; exit 2; }
    done
    preflight || { echo "PREFLIGHT FAIL: do not build"; exit 1; }
    python3 cold38a-work/run_subset38a.py --self-check || exit 1
    python3 cold38bc-work/md5gate38bc.py --self-test || exit 1
    case "$cut" in
      38a|38b)
        run_tier "$cut-default" 12 "$base" "$cand" || exit 1 ;;
      38c)
        # three env tiers, md5-only (audit 2026-12-27 checklist item 1);
        # timing bisect is the default tier at full rounds first
        run_tier "38c-default" 12 "$base" "$cand" || exit 1
        run_tier "38c-slotshare" 1 "$base" "$cand" SA_SLOT_SHARE=1 || exit 1
        run_tier "38c-noregalloc" 1 "$base" "$cand" SA_NO_REGALLOC=1 || exit 1
        # 38d rides with 38c: comdat helpers tier, md5-only
        run_tier "38d-comdat" 1 "$base" "$cand" SA_COMDAT_HELPERS=1 || exit 1 ;;
      38e)
        echo "38e extra: duplicate-label policy must be decided before editing"
        echo "  (assert-fail vs fallback-to-two-pass; checklist item 3)"
        run_tier "38e-default" 12 "$base" "$cand" || exit 1 ;;
    esac
    echo "GATE $cut PASS" ;;
  *) echo "usage: $0 preflight | gate <38a|38b|38c|38e> <baseline_exe> <candidate_exe>"; exit 2 ;;
esac
