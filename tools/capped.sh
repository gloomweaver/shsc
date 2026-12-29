#!/bin/sh
# capped.sh COMMAND...: runs a command and all it starts within 6 GB of memory
# (or $CAP), so that a runaway test program cannot take the machine down.
keep=$(env | sed -n 's/^\(SHSC_[A-Z_]*\|FUZZ_[A-Z]*\|JOBS\|HOWS\|RUNS\|SET\)=.*/-E \1/p')
exec sudo -n --preserve-env="$(env | sed -n 's/^\(SHSC_[A-Z_]*\|FUZZ_[A-Z]*\|JOBS\|HOWS\|RUNS\|SET\)=.*/\1/p' | paste -sd,)" systemd-run -q --scope -p MemoryMax="${CAP:-6G}" -p MemorySwapMax=0 -p OOMPolicy=continue \
  --uid="$(id -u)" --gid="$(id -g)" -E PATH="$PATH" -E HOME="$HOME" $keep "$@"
