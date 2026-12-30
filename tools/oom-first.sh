#!/bin/bash
# oom-first.sh: large processes are the first that the kernel stops when memory runs out.
# Commands that come through `orb` have -950, and children inherit it: the kernel then stops the
# systemd of haskell2-dev and water-dev instead, and with it both machines (2026-12-30, 3 times).
while sleep 2; do
  for p in /proc/[0-9]*; do
    read -r _ rss _ < "$p/statm" || continue
    [ "$rss" -gt 25600 ] || continue # 100 MB
    read -r adj < "$p/oom_score_adj" || continue
    [ "$adj" -lt 0 ] && echo 900 > "$p/oom_score_adj"
  done 2> /dev/null
done
