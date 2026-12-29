#!/usr/bin/env python3
"""bench-diff.py OLD NEW: compares shsc's columns in two outputs of `nofib.py bench`."""
import math, re, sys


def load(f):
    """Compile time, run time and memory of each program, for each compiler."""
    d, hows, size = {}, ["shsc"], 3
    for l in open(f):
        if l[:1] == " ":
            hows = l.split()
        if l.startswith("program"):
            size = len(l.split()[1:]) // len(hows)
        v = re.findall(r"([\d.]+)s?", l[14:])
        if l[:1].isalpha() and len(v) >= 3 and not l.startswith(("program", "shsc", "geometric")) and "not measured" not in l:
            d[l[:14].strip()] = {h: [float(x) for x in v[i * size:][:3]] for i, h in enumerate(hows)}
    return d


def mean(l):
    return math.exp(sum(map(math.log, l)) / len(l))


a, b = load(sys.argv[1]), load(sys.argv[2])
both = [n for n in a if n in b and a[n]["shsc"][1] >= 0.01]
print("new relative to old over %d programs: compile %.3f, run %.3f, memory %.3f" % (
    len(both), *(mean([b[n]["shsc"][i] / a[n]["shsc"][i] for n in both]) for i in range(3))))
for h in ("-O0", "-O1"):
    if all(h in a[n] for n in both):
        print("new run time relative to ghc %s %.2f" % (h, mean([b[n]["shsc"][1] / a[n][h][1] for n in both])))
s = sorted((b[n]["shsc"][1] / a[n]["shsc"][1], n) for n in both)
for title, l in ("faster", s[:8]), ("slower", s[:-9:-1]):
    print(title + ": " + ", ".join("%s %.2f" % (n, r) for r, n in l))
