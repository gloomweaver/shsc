#!/usr/bin/env python3
"""Compiles and runs nofib's imaginary and spectral programs.

  nofib.py check [NAME...]   build with shsc, run on the FAST input, compare
                             stdout and exit code with the program GHC builds
  nofib.py bench [NAME...]   $JOBS at a time: compile time, run time and peak
                             memory on the FAST or $MODE input, and the size of
                             the stripped program, for each of $HOWS
"""
import concurrent.futures as cf, json, math, os, re, shutil, subprocess, sys, tempfile, threading, time

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
NOFIB = os.environ.get("NOFIB", os.path.expanduser("~/ref/nofib"))
GHC = os.environ.get("GHC", os.path.expanduser("~/.ghcup/bin/ghc"))
SHSC = os.environ.get("SHSC", os.path.join(ROOT, "target/release/shsc"))
FLAGS = os.environ.get("SHSC_FLAGS", "").split()  # -O builds through clang
WORK = os.path.expanduser("~/.cache/shsc-nofib")
MODE = os.environ.get("MODE", "FAST")
EXTRA = MODE.lower() if MODE != "NORM" else ""


def programs():
    for suite in ("imaginary", "spectral", "spectral/hartel"):
        for n in sorted(os.listdir(os.path.join(NOFIB, suite))):
            d = os.path.join(NOFIB, suite, n)
            main = [f for f in ("Main.hs", "Main.lhs") if os.path.exists(os.path.join(d, f))]
            if main and os.path.exists(d + "/Makefile"):
                mk = open(d + "/Makefile").read()
                m = re.search(r"^%s_OPTS\s*=(.*)$" % MODE, mk, re.M)
                yield dict(name=n, dir=d, main=main[0], args=m.group(1).split("#")[0].split() if m else [])


def run(cmd, cwd, stdin=None, timeout=60, mb=None):
    """Exit code, stdout, stderr, seconds, peak memory in MB."""
    with tempfile.TemporaryFile() as out, tempfile.TemporaryFile() as err, open(stdin or os.devnull, "rb") as i, tempfile.NamedTemporaryFile("r") as mem:
        t = time.perf_counter()
        # Linux counts the memory of the process that forked, so a direct child
        # of Python would never show less than Python's own.
        cmd = ["/usr/bin/time", "-q", "-f", "%M", "-o", mem.name] + cmd
        pre = ["prlimit", "--data=%d" % (mb << 20)] if mb else []
        p = subprocess.Popen(pre + cmd, cwd=cwd, stdin=i, stdout=out, stderr=err, start_new_session=True)
        timer = threading.Timer(timeout, lambda: os.killpg(p.pid, 9))
        timer.start()
        _, st = os.waitpid(p.pid, 0)
        dt = time.perf_counter() - t
        late = not timer.is_alive()
        timer.cancel()
        p.returncode = os.waitstatus_to_exitcode(st)
        out.seek(0), err.seek(0)
        return "timeout" if late else p.returncode, out.read(), err.read(), dt, int(mem.read().split()[-1:][0] if mem.seek(0) == 0 and os.path.getsize(mem.name) else 0) / 1024


def builds():
    """Each checkout builds in a folder of its own, since several may be at work."""
    return os.path.join(WORK, "builds" + ROOT.replace("/", "-"))


def build(p, how):
    """Compiles in a fresh copy of the program's directory."""
    d = os.path.join(builds(), how, p["name"])
    shutil.rmtree(d, ignore_errors=True)
    shutil.copytree(p["dir"], d)
    if "hartel" in p["dir"]:
        for f in ("Fast2haskell.hs", "Fast2haskell2.hs"):
            shutil.copy(os.path.join(p["dir"], "..", f), os.path.join(builds(), how))
    exe = os.path.join(d, "prog.exe")
    if how in ("shsc", "shsc-O"):
        cmd = [SHSC, "build", *(["-O"] if how == "shsc-O" else FLAGS), "-i" + NOFIB + "/nofib-common", p["main"], "-o", exe]
    else:
        cmd = [GHC, "-v0", "-w", how, "-i.:" + NOFIB + "/nofib-common", "-outputdir", ".", "-package", "containers", "-package", "array", "-o", exe, p["main"]]
    r = run(cmd, d, timeout=120)
    return exe, d, r


def execute(p, exe, d, timeout=60):
    stdin = [os.path.join(p["dir"], p["name"] + "." + s) for s in (EXTRA + "stdin", "stdin")]
    stdin = next((s for s in stdin if os.path.exists(s)), None)
    return run([exe] + p["args"], d, stdin, timeout, 3000 + (8192 if "/shsc" in exe else 0))


def reference(p):
    f = os.path.join(WORK, "ref-%s-%s.json" % (MODE, p["name"]))
    if not os.path.exists(f):
        exe, d, r = build(p, "-O1")
        res = ["ghc", r[2].decode()[:300]]
        if r[0] == 0:
            r = execute(p, exe, d)
            res = [r[0], r[1].decode("latin1")]
        json.dump(res, open(f, "w"))
    return json.load(open(f))


def check(p):
    code, out = reference(p)
    if code == "ghc":
        return "skipped", "GHC does not compile it: " + out.replace("\n", " ")
    exe, d, r = build(p, "shsc")
    if r[0] != 0:
        return "compile", r[2].decode("utf-8", "replace")[:300]
    r = execute(p, exe, d, 20)
    if (r[0], r[1].decode("latin1")) != (code, out):
        got = r[1].decode("latin1")
        at = next((i for i, (a, b) in enumerate(zip(got, out)) if a != b), min(len(got), len(out)))
        return "run", "exit %s (wanted %s), differs at byte %d; %r / %r; %s" % (
            r[0], code, at, got[at:at + 40], out[at:at + 40], r[2].decode("utf-8", "replace")[:200])
    return "ok", ""


def main():
    os.makedirs(WORK, exist_ok=True)
    names = set(sys.argv[2:])
    ps = [p for p in programs() if not names or p["name"] in names]
    if sys.argv[1] == "check":
        count = {}
        with cf.ThreadPoolExecutor(6) as ex:
            for p, (r, msg) in zip(ps, ex.map(check, ps)):
                count[r] = count.get(r, 0) + 1
                if r != "ok":
                    print("%-8s %s: %s" % (r, p["name"], msg.strip().replace("\n", " | ")))
        print("%d of %d pass  %s" % (count.get("ok", 0), len(ps), count))
        return
    hows = os.environ.get("HOWS", "-O0 -O1 shsc shsc-O").split()
    print("%-14s" % "" + "".join("%33s" % h for h in hows))
    print("%-14s" % "program" + "%9s %8s %7s %6s" % ("compile", "run", "memory", "size") * len(hows))
    show = lambda row: "".join("%8.3fs %7.3fs %7.1f %6.2f" % r for r in row)
    rows = []

    def measure(p):
        row = []
        for h in hows:
            bs = [build(p, h) for _ in range(2)]
            exe, d, b = bs[-1]
            if b[0] != 0:
                return None
            rs = [execute(p, exe, d) for _ in range(3)]
            if any(r[0] == "timeout" for r in rs):
                return None
            subprocess.run(["strip", exe], check=True)
            size = os.path.getsize(exe) / 1e6
            row.append((min(b[2][3] for b in bs), min(r[3] for r in rs), max(r[4] for r in rs), size))
        return row

    # Two programs at a time leave most cores idle.
    with cf.ThreadPoolExecutor(int(os.environ.get("JOBS", "2"))) as ex:
        for p, row in zip(ps, ex.map(measure, ps)):
            if row is None:
                print("%-14s not measured" % p["name"], flush=True)
                continue
            print("%-14s" % p["name"] + show(row), flush=True)
            rows.append(row)
    # The mean of the ratios is the ratio of these means.
    mean = [tuple(math.exp(sum(math.log(row[i][k]) for row in rows) / len(rows)) for k in range(4)) for i in range(len(hows))]
    print("%-14s" % "geometric mean" + show(mean) + "  (%d programs)" % len(rows))
    base = mean[hows.index("-O1")] if "-O1" in hows else mean[0]
    for h, m in zip(hows, mean):
        print("%-7s relative to %s: compile %.3f, run %.3f, memory %.3f, size %.3f" % (h, "ghc -O1" if "-O1" in hows else hows[0], *(x / y for x, y in zip(m, base))))


if __name__ == "__main__":
    main()
