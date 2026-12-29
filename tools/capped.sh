#!/bin/sh
# capped.sh COMMAND...: runs a command and all it starts within 6 GB of memory
# (or $CAP), so that a runaway test program cannot take the machine down.
exec sudo -n systemd-run -q --scope -p MemoryMax="${CAP:-6G}" -p MemorySwapMax=0 -p OOMPolicy=continue \
  --uid="$(id -u)" --gid="$(id -g)" -E PATH="$PATH" -E HOME="$HOME" "$@"
