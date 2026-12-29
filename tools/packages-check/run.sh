#!/bin/sh
# Programs with many packages from Hackage; the expected output is that of GHC 9.10.3.
# Needs the network the first time, and zlib. Usage: run.sh [SHSC]
cd "$(dirname "$0")" || exit 1
shsc=${1:-../../target/release/shsc}
case $shsc in /*) ;; *) shsc=$PWD/$shsc ;; esac
tmp=$(mktemp -d); trap 'rm -rf "$tmp"' EXIT
bad=0
check() { # NAME OPTION < output
  if sed '/^Finished in/d' | diff - "$1.out" > "$tmp/diff"; then
    echo "$1 $2 ok"
  else
    echo "$1 $2 FAILED"; head -20 "$tmp/diff" "$tmp/err"; bad=1
  fi
}
for p in values io; do
  for o in "" -O; do $shsc run $o $p.hs 2> "$tmp/err" > "$tmp/out"; check $p $o < "$tmp/out"; done
done
# A project, as it has to be linked with a C library.
(cd "$tmp" && $shsc init web && cd web && $shsc install async bytestring http-client http-types wai warp hspec hspec-core QuickCheck && $shsc link zlib) > "$tmp/err" 2>&1
cp web.hs "$tmp/web/src/Main.hs"
for o in "" -O; do (cd "$tmp/web" && $shsc run $o 2> "$tmp/err" > "$tmp/out"); check web $o < "$tmp/out"; done
exit $bad
