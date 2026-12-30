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
for p in values io lens; do
  for o in "" -O; do $shsc run $o $p.hs 2> "$tmp/err" > "$tmp/out"; check $p $o < "$tmp/out"; done
done
# Projects, as they have to be linked with a C library.
project() { # NAME PACKAGE...
  p=$1; shift
  (cd "$tmp" && $shsc init $p && cd $p && $shsc install "$@" && $shsc link zlib) > "$tmp/err" 2>&1
  if [ -d $p ]; then cp $p/*.hs "$tmp/$p/src/"; else cp $p.hs "$tmp/$p/src/Main.hs"; fi
  for o in "" -O; do (cd "$tmp/$p" && $shsc run $o 2> "$tmp/err" > "$tmp/out"); check $p $o < "$tmp/out"; done
}
project web async bytestring http-client http-types wai warp hspec hspec-core QuickCheck zlib
project splices aeson bytestring http-client http-types servant text wai warp
project server aeson bytestring http-client http-types servant servant-server text wai warp
project client aeson http-client servant servant-client servant-server text warp
exit $bad
