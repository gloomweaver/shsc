#!/usr/bin/env python3
"""ab.py OLD NEW [NAMES]: run time (CPU time, best of interleaved runs) of nofib
programs built by two shsc binaries. Meant for a machine with other work on it."""
import concurrent.futures as cf
import math, os, subprocess, sys, tempfile

here = os.path.dirname(os.path.abspath(__file__))
src = open(here + "/nofib.py").read().rsplit("\nmain()", 1)[0]
N = {"__file__": here + "/nofib.py", "__name__": "nofib"}
exec(compile(src, "nofib.py", "exec"), N)
bins, names = [os.path.abspath(b) for b in sys.argv[1:3]], set(sys.argv[3:])


def cpu(exe, p, d):
    f = next((s for s in (os.path.join(p["dir"], p["name"] + "." + x) for x in (N["EXTRA"] + "stdin", "stdin")) if os.path.exists(s)), os.devnull)
    with open(f, "rb") as i:
        q = subprocess.Popen([exe] + p["args"], cwd=d, stdin=i, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        _, _, ru = os.wait4(q.pid, 0)
    return ru.ru_utime + ru.ru_stime


def build(p):
    exes = []
    for k, b in enumerate(bins):
        N["SHSC"] = b
        N["builds"] = lambda k=k: "%s/%d" % (tmp, k)
        exe, d, r = N["build"](p, "shsc")
        if r[0]:
            print(p["name"], r[2][:200], file=sys.stderr)
            return None
        exes.append((exe, d))
    return exes


def measure(p, exes):
    best = [9e9] * len(bins)
    for _ in range(int(os.environ.get("RUNS", "3"))):
        for k, (e, d) in enumerate(exes or []):
            best[k] = min(best[k], cpu(e, p, d))
    return best


with tempfile.TemporaryDirectory(dir=os.path.dirname(N["WORK"])) as tmp, cf.ThreadPoolExecutor(2) as ex:
    ps = [p for p in N["programs"]() if p["name"] != "secretary" and (not names or p["name"] in names)]
    exes = [build(p) for p in ps]
    rs = zip([p["name"] for p in ps], ex.map(measure, ps, exes))
    rs = sorted((b[1] / b[0], n, b) for n, b in rs if b[0] >= 0.01 and b[0] < 9e9)
print("new/old CPU time %.3f over %d programs" % (math.exp(sum(math.log(r[0]) for r in rs) / len(rs)), len(rs)))
for r, n, b in rs[:8] + rs[-8:] if len(rs) > 16 else rs:
    print("  %-14s %.2f  (%.3f to %.3f)" % (n, r, *b))
