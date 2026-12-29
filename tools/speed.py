#!/usr/bin/env python3
"""speed.py [NAME...]: CPU time and allocation of nofib's programs, for comparing compilers.

Builds with every compiler in $HOWS first, then runs all versions of a program in turns
and takes the lowest CPU time of $RUNS, which other work in the machine disturbs least.
A way to build is ghc, or NAME=PATH of a shsc, with -O added as NAME=PATH,-O.
"""
import concurrent.futures as cf, importlib.util, math, os, re, resource, shutil, subprocess, sys

sys.argv, names = ["nofib.py"], sys.argv[1:]
here = os.path.dirname(os.path.abspath(__file__))
spec = importlib.util.spec_from_file_location("nofib", here + "/nofib.py")
n = importlib.util.module_from_spec(spec)
spec.loader.exec_module(n)

HOWS = os.environ.get("HOWS", "ghc now=%s,-O" % n.SHSC).split()
RUNS = int(os.environ.get("RUNS", "5"))


def build(p, how):
    name, _, rest = how.partition("=")
    if name == "ghc":
        exe, d, _ = n.build(p, "-O1") if not os.path.exists(os.path.join(n.builds(), "-O1", p["name"], "prog.exe")) else (os.path.join(n.builds(), "-O1", p["name"], "prog.exe"), os.path.join(n.builds(), "-O1", p["name"]), 0)
        return exe, d
    shsc, *flags = rest.split(",")
    d = os.path.join(n.builds(), "speed-" + name, p["name"])
    shutil.rmtree(d, ignore_errors=True)
    shutil.copytree(p["dir"], d)
    if "hartel" in p["dir"]:
        for f in ("Fast2haskell.hs", "Fast2haskell2.hs"):
            shutil.copy(os.path.join(p["dir"], "..", f), os.path.dirname(d))
    exe = d + "/prog.exe"
    r = subprocess.run([shsc, "build", *flags, "-i" + n.NOFIB + "/nofib-common", p["main"], "-o", exe], cwd=d, capture_output=True)
    return (exe, d) if r.returncode == 0 else (None, r.stderr.decode()[:200])


def once(p, exe, d, stats=False):
    stdin = [os.path.join(p["dir"], p["name"] + "." + s) for s in (n.EXTRA + "stdin", "stdin")]
    stdin = next((s for s in stdin if os.path.exists(s)), os.devnull)
    limit = lambda: resource.setrlimit(resource.RLIMIT_CPU, (20, 20))
    env = dict(os.environ, SHSC_GC_STATS="1") if stats else os.environ
    with open(stdin, "rb") as i, open(os.devnull, "wb") as null:
        q = subprocess.Popen([exe] + p["args"], cwd=d, stdin=i, stdout=null, stderr=subprocess.PIPE if stats else null, env=env, preexec_fn=limit)
        err = q.stderr.read().decode("utf-8", "replace") if stats else ""
        _, _, u = os.wait4(q.pid, 0)
        q.returncode = 0
    return u.ru_utime + u.ru_stime, err


def measure(p):
    got = {}
    for h in HOWS:
        exe, d = p["built"][h]
        if exe is None or not os.path.exists(exe):
            return None
        got[h] = [once(p, exe, d)[0]]
    for _ in range(RUNS - 1):
        for h in HOWS:
            got[h].append(once(p, *p["built"][h])[0])
    row = []
    for h in HOWS:
        text = once(p, *p["built"][h], stats=True)[1] if h.partition("=")[0] != "ghc" else ""
        gc = re.search(r"collections, ([\d.]+) s", text)
        mb = re.search(r"allocated (\d+) MB", text)
        row.append((min(got[h]), float(gc.group(1)) if gc else 0, int(mb.group(1)) if mb else 0))
    return row


ps = [p for p in n.programs() if (not names or p["name"] in names) and p["name"] != "secretary"]
with cf.ThreadPoolExecutor(int(os.environ.get("JOBS", "5"))) as ex:
    for p, h, b in [(p, h, ex.submit(build, p, h)) for p in ps for h in HOWS]:
        p.setdefault("built", {})[h] = b.result()
        if b.result()[0] is None:
            print("does not build:", p["name"], h, b.result()[1])
labels = [h.partition("=")[0] for h in HOWS]
print("%-14s" % "" + "".join("%9s %6s %6s" % (l, "gc", "MB") for l in labels) + "   last/first")
logs = []
with cf.ThreadPoolExecutor(3) as ex:
    for p, row in zip(ps, ex.map(measure, ps)):
        if row is None:
            continue
        print("%-14s" % p["name"] + "".join("%8.3fs %6.3f %6d" % r for r in row) + "%9.2f" % (row[-1][0] / max(row[0][0], 1e-4)))
        if row[0][0] > 0.01:
            logs.append([math.log(max(r[0], 1e-4)) for r in row])
for i, l in enumerate(labels[1:], 1):
    print("%s / %s: %.3f  (geometric mean, %d programs)" % (l, labels[0], math.exp(sum(r[i] - r[0] for r in logs) / len(logs)), len(logs)))
