#!/bin/sh
# Programs with many packages from Hackage; the expected output is that of GHC 9.10.3.
# Needs the network the first time. Usage: run.sh [SHSC]
cd "$(dirname "$0")" || exit 1
shsc=${1:-../../target/release/shsc}
bad=0
for p in values io; do
  for o in "" -O; do
    if $shsc run $o $p.hs 2> /tmp/packages-check.err | diff - $p.out > /tmp/packages-check.diff; then
      echo "$p $o ok"
    else
      echo "$p $o FAILED"; head -20 /tmp/packages-check.diff /tmp/packages-check.err; bad=1
    fi
  done
done
exit $bad
