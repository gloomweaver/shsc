#!/usr/bin/env python3
"""cost.py [NAME...]: what the compiler costs on nofib: time and size, for comparing compilers.

Every way to build in $HOWS (NAME=PATH of a shsc, or NAME=PATH,-O) builds each program
$RUNS times without saved results. Prints the sums of the lowest CPU times in seconds, of
the elapsed times, and of the sizes of the stripped programs in KB.
"""
import concurrent.futures as cf, importlib.util, os, shutil, subprocess, sys, tempfile, time

sys.argv, names = ["nofib.py"], sys.argv[1:]
here = os.path.dirname(os.path.abspath(__file__))
spec = importlib.util.spec_from_file_location("nofib", here + "/nofib.py")
n = importlib.util.module_from_spec(spec)
spec.loader.exec_module(n)
HOWS = os.environ.get("HOWS", "now=%s now-O=%s,-O" % (n.SHSC, n.SHSC)).split()
RUNS = int(os.environ.get("RUNS", "5"))


def cost(p):
    row = {}
    with tempfile.TemporaryDirectory() as tmp:
        d = os.path.join(tmp, "p")
        shutil.copytree(p["dir"], d)
        if "hartel" in p["dir"]:
            for f in ("Fast2haskell.hs", "Fast2haskell2.hs"):
                shutil.copy(os.path.join(p["dir"], "..", f), tmp)
        for _ in range(RUNS):
            for h in HOWS:
                name, _, rest = h.partition("=")
                shsc, *flags = rest.split(",")
                t = time.perf_counter()
                q = subprocess.Popen([shsc, "build", *flags, "-i" + n.NOFIB + "/nofib-common", p["main"], "-o", d + "/prog.exe"], cwd=d,
                                     stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, env=dict(os.environ, SHSC_SAVED="0"))
                _, st, u = os.wait4(q.pid, 0)
                q.returncode = st
                if st:
                    return None
                now = (u.ru_utime + u.ru_stime, time.perf_counter() - t)
                if name not in row:
                    subprocess.run(["strip", d + "/prog.exe"])
                    row[name] = (*now, os.path.getsize(d + "/prog.exe") / 1024)
                else:
                    row[name] = (*map(min, now, row[name]), row[name][2])
    return row


ps = [p for p in n.programs() if (not names or p["name"] in names) and p["name"] != "secretary"]
with cf.ThreadPoolExecutor(int(os.environ.get("JOBS", "3"))) as ex:
    rows = [r for r in ex.map(cost, ps) if r]
print("%-12s %9s %9s %9s   %d programs" % ("", "CPU s", "elapsed", "KB", len(rows)))
for h in HOWS:
    print("%-12s %9.2f %9.2f %9.0f" % (h.partition("=")[0], *(sum(r[h.partition("=")[0]][i] for r in rows) for i in range(3))))
