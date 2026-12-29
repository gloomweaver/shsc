#!/bin/bash
# Checks every library module on its own and lists the errors.
root=$(cd "$(dirname "$0")/.." && pwd); d=$(mktemp -d); cd "$root/lib"
one() { m=$(echo "${2%.hs}" | tr / .); f=$3/try_${m//./_}.hs; printf 'import %s ()\nmain :: IO ()\nmain = return ()\n' "$m" > "$f"
  "$1/target/release/shsc" dump core "$f" > /dev/null 2> "$f.err" || { echo "== $m"; head -${N:-6} "$f.err"; }; }
export -f one
find . -name '*.hs' ! -path ./Prelude.hs | sed 's|^\./||' | sort | xargs -P6 -I{} bash -c "one $root {} $d"
rm -rf "$d"
