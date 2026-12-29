#!/bin/bash
# Runs the projects in tests/packages, which use packages from Hackage with C code,
# and compares what they print. `-O` and other words go to `shsc run`.
root=$(cd "$(dirname "$0")/.." && pwd)
bad=0
for d in "$root"/tests/packages/*/; do
  n=$(basename "$d")
  if (cd "$d" && timeout 120 "$root/target/release/shsc" run "$@" 2>&1 < /dev/null) | diff - "$d/expected"; then echo "ok $n"; else echo "DIFF $n"; bad=1; fi
done
exit $bad
