#!/usr/bin/env python3
"""prof.py [-a] PROGRAM [ARGS...]: where a compiled program spends its CPU time,
or with -a where it allocates (programs built with -O)."""
import bisect, collections, os, subprocess, sys, tempfile
allocation = sys.argv[1] == "-a"
if allocation:
    del sys.argv[1]
here = os.path.dirname(os.path.abspath(__file__))
tmp = tempfile.mkdtemp()
so = tmp + "/sample.so"
subprocess.check_call(["cc", "-O2", "-w", "-shared", "-fPIC", "-o", so, here + "/prof/sample.c", "-ldl"])
env = dict(os.environ, LD_PRELOAD=so, PROF_OUT=tmp + "/out")
r = allocation or subprocess.run(sys.argv[1:], env=env, stdout=subprocess.DEVNULL)
syms = sorted((int(a, 16), n) for a, t, n in (l.split(None, 2) for l in subprocess.check_output(["nm", "--defined-only", sys.argv[1]], text=True).splitlines()) if t in "tTwW")
at = [a for a, _ in syms]
count = collections.Counter()
if allocation:
    r = subprocess.run(sys.argv[1:], env=dict(os.environ, SHSC_GC_STATS="3"), stdout=subprocess.DEVNULL, stderr=subprocess.PIPE)
    base = next(a for a, n in syms if n.strip() == "hs_refill")
    for l in r.stderr.decode("utf-8", "replace").splitlines():
        if l.startswith("allocates "):
            _, a, n = l.split()
            count[syms[bisect.bisect_right(at, base + (int(a, 16) ^ 1 << 63) - (1 << 63)) - 1][1].strip()] += int(n)
    total = sum(count.values()) or 1
    print("%d MB" % (total / 32))
    for n, c in count.most_common(int(os.environ.get("TOP", "14"))):
        print("%5.1f%% %s" % (100 * c / total, n))
    sys.exit()
for l in open(tmp + "/out"):
    l = l.strip()
    try:
        count[syms[bisect.bisect_right(at, int(l, 16)) - 1][1].strip()] += 1
    except ValueError:
        count["[lib] " + l] += 1
total = sum(count.values()) or 1
print("exit %d, %d samples of 1 ms" % (r.returncode, total))
for n, c in count.most_common(int(os.environ.get("TOP", "14"))):
    print("%5.1f%% %s" % (100 * c / total, n))
