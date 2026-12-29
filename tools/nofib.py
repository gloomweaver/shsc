#!/usr/bin/env python3
"""Compiles and runs nofib's imaginary and spectral programs.

  nofib.py check [NAME...]   build with ghs, run on the FAST input, compare
                             stdout and exit code with the program GHC builds
  nofib.py bench [NAME...]   one at a time: compile time, run time and peak
                             memory on the FAST or $MODE input against
                             ghc -O0 and ghc -O1
"""
import concurrent.futures as cf, json, os, re, shutil, subprocess, sys, tempfile, threading, time

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
NOFIB = os.environ.get("NOFIB", os.path.expanduser("~/ref/nofib"))
GHC = os.environ.get("GHC", os.path.expanduser("~/.ghcup/bin/ghc"))
GHS = os.environ.get("GHS", os.path.join(ROOT, "target/release/ghs"))
WORK = os.path.expanduser("~/.cache/ghs-nofib")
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
    with tempfile.TemporaryFile() as out, tempfile.TemporaryFile() as err, open(stdin or os.devnull, "rb") as i:
        t = time.perf_counter()
        pre = ["prlimit", "--data=%d" % (mb << 20)] if mb else []
        p = subprocess.Popen(pre + cmd, cwd=cwd, stdin=i, stdout=out, stderr=err)
        timer = threading.Timer(timeout, p.kill)
        timer.start()
        _, st, ru = os.wait4(p.pid, 0)
        dt = time.perf_counter() - t
        late = not timer.is_alive()
        timer.cancel()
        p.returncode = os.waitstatus_to_exitcode(st)
        out.seek(0), err.seek(0)
        return "timeout" if late else p.returncode, out.read(), err.read(), dt, ru.ru_maxrss / 1024


def build(p, how):
    """Compiles in a fresh copy of the program's directory."""
    d = os.path.join(WORK, how, p["name"])
    shutil.rmtree(d, ignore_errors=True)
    shutil.copytree(p["dir"], d)
    if "hartel" in p["dir"]:
        for f in ("Fast2haskell.hs", "Fast2haskell2.hs"):
            shutil.copy(os.path.join(p["dir"], "..", f), os.path.join(WORK, how))
    exe = os.path.join(d, "prog.exe")
    if how == "ghs":
        cmd = [GHS, "build", "-i" + NOFIB + "/nofib-common", p["main"], "-o", exe]
    else:
        cmd = [GHC, "-v0", "-w", how, "-i.:" + NOFIB + "/nofib-common", "-outputdir", ".", "-package", "containers", "-package", "array", "-o", exe, p["main"]]
    r = run(cmd, d, timeout=120)
    return exe, d, r


def execute(p, exe, d, timeout=60):
    stdin = [os.path.join(p["dir"], p["name"] + "." + s) for s in (EXTRA + "stdin", "stdin")]
    stdin = next((s for s in stdin if os.path.exists(s)), None)
    return run([exe] + p["args"], d, stdin, timeout, 3000 + (8192 if "/ghs/" in exe else 0))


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
    exe, d, r = build(p, "ghs")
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
    hows = ["ghs", "-O0", "-O1"]
    print("%-14s" % "" + "".join("%26s" % h for h in hows))
    print("%-14s" % "program" + "%9s %8s %7s" % ("compile", "run", "MB") * 3)
    ratios = {h: [] for h in hows}
    for p in ps:
        row, ok = [], True
        for h in hows:
            exe, d, b = build(p, h)
            if b[0] != 0:
                ok = False
                break
            b2 = min((build(p, h)[2][3] for _ in range(1)), default=b[3])
            rs = [execute(p, exe, d) for _ in range(3)]
            ok = ok and rs[0][0] != "timeout"
            row.append((min(b[3], b2), min(r[3] for r in rs), max(r[4] for r in rs)))
        if not ok:
            continue
        print("%-14s" % p["name"] + "".join("%8.3fs %7.3fs %7.1f" % r for r in row), flush=True)
        for h, r in zip(hows, row):
            ratios[h].append((row[0][0] / r[0], row[0][1] / r[1], row[0][2] / r[2]))
    for h in hows[1:]:
        g = [1.0, 1.0, 1.0]
        for r in ratios[h]:
            for i in range(3):
                g[i] *= r[i] ** (1 / len(ratios[h]))
        print("ghs relative to ghc %s over %d programs (geometric mean): compile %.3f, run %.2f, memory %.2f" % (h, len(ratios[h]), *g))


main()
