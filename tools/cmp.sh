#!/bin/bash
# Builds each program with GHC -O0 and shsc, compares stdout and exit code.
one() {
  root=$1 f=$2 n=$(basename "$2" .hs); d=/tmp/cmp/$n; mkdir -p "$d/o"
  ~/.ghcup/bin/ghc -v0 -O0 $(grep -ho "OPTIONS_GHC -threaded" "$f" /dev/null | cut -c13-) -i"$(dirname "$f")" -outputdir "$d/o" -o "$d/g" "$f" 2> "$d/g.err" || { echo "GHC-FAIL $n: $(head -5 "$d/g.err")"; return; }
  "$root/target/debug/shsc" build "$f" -o "$d/h" 2> "$d/h.err" || { echo "BUILD $n: $(head -5 "$d/h.err")"; return; }
  timeout 20 "$d/g" > "$d/g.out" 2> "$d/g.err" < /dev/null; a=$?
  timeout 20 "$d/h" > "$d/h.out" 2> "$d/h.err" < /dev/null; b=$?
  # Two programs that both hang have not been compared.
  if [ $a = 124 ]; then echo "GHC-TIMEOUT $n (shsc: $b)"; return; fi
  if [ $a = $b ] && cmp -s "$d/g.out" "$d/h.out"; then echo "ok $n"; else echo "DIFF $n ($a/$b)"; diff "$d/g.out" "$d/h.out" | head -20; head -3 "$d/h.err"; fi
}
export -f one
root=$(cd "$(dirname "$0")/.." && pwd)
[ $# = 0 ] && set -- "$root"/tests/run/*.hs
printf '%s\n' "$@" | xargs -P6 -I{} bash -c "one $root {}"
