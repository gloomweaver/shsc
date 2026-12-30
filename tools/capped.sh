#!/bin/sh
# capped.sh COMMAND...: runs a command and all it starts within 6 GB of memory
# (or $CAP), so that a runaway test program cannot take the machine down.
# All commands that run like this share 10 GB, as other machines use the same memory.
# Waits up to $WAIT seconds (600) while too little is free, then gives up with exit code 75.
total=10G
cap=${CAP:-6G}
# To start, there must be 3 GB more free than the command may take, but 7 GB are always enough.
need=$(echo "$cap" | awk '{n = $1 + 3; if ($1 !~ /G$/) n = 4; print (n > 7 ? 7 : n) * 1048576}')
free() { awk '/^MemAvailable/ {print $2}' /proc/meminfo; }
left=${WAIT:-600}
while [ "$(free)" -lt "$need" ]; do
  if [ "$left" -le 0 ]; then
    echo "capped.sh: not started, only $(($(free) / 1048576)) GB of memory are free" >&2
    exit 75
  fi
  [ "$left" = "${WAIT:-600}" ] && echo "capped.sh: waits for memory, $(($(free) / 1048576)) GB are free" >&2
  sleep 5
  left=$((left - 5))
done
# Commands that come through `orb` are the last that the kernel stops when memory runs out.
# It would stop the systemd of each machine before them, and with it the machines.
echo 900 > /proc/self/oom_score_adj
sudo -n systemctl set-property --runtime shsc.slice MemoryMax=$total MemorySwapMax=0 || exit 75
keep=$(env | sed -n 's/^\(SHSC_[A-Z_]*\|FUZZ_[A-Z]*\|JOBS\|HOWS\|RUNS\|SET\)=.*/-E \1/p')
exec sudo -n --preserve-env="$(env | sed -n 's/^\(SHSC_[A-Z_]*\|FUZZ_[A-Z]*\|JOBS\|HOWS\|RUNS\|SET\)=.*/\1/p' | paste -sd,)" systemd-run -q --scope --slice=shsc.slice -p MemoryMax="$cap" -p MemorySwapMax=0 -p OOMPolicy=continue \
  --uid="$(id -u)" --gid="$(id -g)" -E PATH="$PATH" -E HOME="$HOME" $keep "$@"
