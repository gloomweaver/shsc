#!/usr/bin/env python3
"""bench-diff.py OLD NEW: compares shsc's columns in two outputs of `nofib.py bench`."""
import math, re, sys


def load(f):
    d = {}
    for l in open(f):
        v = re.findall(r"([\d.]+)s?", l[14:])
        if l[:1].isalpha() and len(v) >= 3 and not l.startswith(("program", "shsc")) and "not measured" not in l:
            d[l[:14].strip()] = [float(x) for x in v]
    return d


def mean(l):
    return math.exp(sum(map(math.log, l)) / len(l))


a, b = load(sys.argv[1]), load(sys.argv[2])
both = [n for n in a if n in b and a[n][1] >= 0.01]
print("new relative to old over %d programs: compile %.3f, run %.3f, memory %.3f" % (
    len(both), *(mean([b[n][i] / a[n][i] for n in both]) for i in range(3))))
if all(len(a[n]) == 9 for n in both):
    print("new run time relative to ghc -O0 %.2f, -O1 %.2f" % tuple(mean([b[n][1] / a[n][i] for n in both]) for i in (4, 7)))
s = sorted((b[n][1] / a[n][1], n) for n in both)
for title, l in ("faster", s[:8]), ("slower", s[:-9:-1]):
    print(title + ": " + ", ".join("%s %.2f" % (n, r) for r, n in l))
