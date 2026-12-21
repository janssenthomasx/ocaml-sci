#!/bin/sh
# Regression test: batch build-asm cache key must not depend on the
# spelling of the unit path (relative / ./x / dir/../x / absolute),
# the cwd, or the spelling of SA_PATH entries.  The same units under
# any spelling must hit the entries stored by the first run, output
# bytes must stay identical, and a content change must still miss.
# Usage: tools/test_cache_key_pathnorm.sh [path-to-sa-binary]
set -eu
SA=${1:-./_build/default/bin/main.exe}
case "$SA" in /*) ;; *) SA=$(pwd)/$SA ;; esac
WORK=$(mktemp -d)
trap 'rm -rf "$WORK"' EXIT
mkdir -p "$WORK/units/sub" "$WORK/cache" "$WORK/out"
cat > "$WORK/units/unit_a.sa" <<'EOF'
@extern sa_print_bytes(&msg: ptr, len: u64) -> void
@const MSG = utf8:"hello A\n"
@main() -> i32:
L_ENTRY:
    call @sa_print_bytes(&MSG, 8)
    return 0
EOF
sed 's/hello A/hello B/' "$WORK/units/unit_a.sa" > "$WORK/units/unit_b.sa"

run() { # run <label> <expected_hits> <cmd...>
  label=$1; want=$2; shift 2
  out=$("$@" 2>&1)
  hits=$(printf '%s\n' "$out" | sed -n 's/.*cache_hits=\([0-9]*\).*/\1/p')
  if [ "$hits" != "$want" ]; then
    echo "FAIL $label: cache_hits=$hits want $want" >&2
    printf '%s\n' "$out" >&2
    exit 1
  fi
  echo "ok $label cache_hits=$hits"
}

cd "$WORK"
run cold-relative 0 "$SA" build-asm --timing --cache-dir cache \
  --out-dir out units/unit_a.sa units/unit_b.sa
md5sum out/unit_a.s out/unit_b.s > cold.md5
entries=$(ls cache | wc -l)
[ "$entries" -eq 2 ] || { echo "FAIL cold entries=$entries want 2" >&2; exit 1; }

run absolute 2 "$SA" build-asm --timing --cache-dir cache \
  --out-dir out "$WORK/units/unit_a.sa" "$WORK/units/unit_b.sa"
run dot-and-dotdot 2 "$SA" build-asm --timing --cache-dir cache \
  --out-dir out ./units/unit_a.sa units/sub/../unit_b.sa
run jobs2-absolute 2 "$SA" build-asm --timing --jobs 2 --cache-dir cache \
  --out-dir out "$WORK/units/unit_a.sa" "$WORK/units/unit_b.sa"
# Different cwd, absolute paths: cwd alone must not rekey.
run other-cwd 2 sh -c 'cd / && exec "$0" build-asm --timing \
  --cache-dir "$1/cache" --out-dir "$1/out" \
  "$1/units/unit_a.sa" "$1/units/unit_b.sa"' "$SA" "$WORK"
entries=$(ls cache | wc -l)
[ "$entries" -eq 2 ] || { echo "FAIL spelling entries=$entries want 2" >&2; exit 1; }
md5sum -c cold.md5 >/dev/null

# SA_PATH spelling equivalence (adding SA_PATH itself may rekey once;
# respelling the same entry must not).
run sa-path-abs 0 env "SA_PATH=$WORK/units" "$SA" build-asm --timing \
  --cache-dir cache --out-dir out units/unit_a.sa units/unit_b.sa
run sa-path-relative 2 env "SA_PATH=units" "$SA" build-asm --timing \
  --cache-dir cache --out-dir out units/unit_a.sa units/unit_b.sa
run sa-path-dot-colon 2 env "SA_PATH=./units:" "$SA" build-asm --timing \
  --cache-dir cache --out-dir out ./units/unit_a.sa units/unit_b.sa

# Content change must still miss exactly the changed unit.
sed -i 's/hello A/hello A2/' units/unit_a.sa
run content-changed 1 "$SA" build-asm --timing --cache-dir cache \
  --out-dir out units/unit_a.sa units/unit_b.sa

echo "PASS cache key path normalization"
