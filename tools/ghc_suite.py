#!/usr/bin/env python3
"""Runs GHC's own `compile_and_run` tests through shsc.

  ghc_suite.py select              find the Haskell 2010 tests (slow, uses GHC)
  ghc_suite.py run [NAME...]       run them and print a summary
  ghc_suite.py all                 also those that turn extensions on in the
                                   file or import GHC's own modules
  ghc_suite.py dir DIR...          every test of these directories that needs no
                                   special setup, also those that only have to
                                   compile or that have to be rejected

A test is selected when GHC compiles it with -XHaskell2010 and nothing else, it
needs no packages besides base, array and containers, and the program GHC builds
prints the recorded output. Exit code and stdout count; stderr is ignored.
"""
import concurrent.futures as cf, glob, json, os, resource, re, subprocess, sys, tempfile, shutil

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
TESTS = os.environ.get("GHC_TESTS", os.path.expanduser("~/ref/ghc/testsuite/tests"))
LIST = os.path.join(ROOT, "tests/suites/haskell2010.json")
GHC = os.environ.get("GHC", os.path.expanduser("~/.ghcup/bin/ghc"))
SHSC = os.environ.get("SHSC", os.path.join(ROOT, "target/release/shsc"))
FLAGS = os.environ.get("SHSC_FLAGS", "").split()  # -O builds through clang
JOBS = int(os.environ.get("JOBS", "6"))


class Any:
    """Stands in for everything of GHC's test driver that is not needed."""
    def __call__(self, *a, **k): return self
    def __getattr__(self, n): return self
    def __getitem__(self, n): return self
    def __iter__(self): return iter(())
    def __bool__(self): return False
    def __add__(self, o): return self
    __radd__ = __or__ = __and__ = __add__
    def __eq__(self, o): return False
    def __lt__(self, o): return False
    __gt__ = __le__ = __ge__ = __lt__
    __hash__ = object.__hash__


class Env(dict):
    def __missing__(self, k):
        import builtins
        return getattr(builtins, k) if hasattr(builtins, k) else Any()


def tests(kinds=("compile_and_run",)):
    out = []
    for f in sorted(glob.glob(TESTS + "/**/all.T", recursive=True)):
        hows = {k: object() for k in kinds}
        def test(name, setup, how, args, d=os.path.dirname(f)):
            for kind in [k for k in hows if how is hows[k]]:
                codes = [s[1] for s in flat(setup) if isinstance(s, tuple) and s[0] == "exit"]
                opts = " ".join(str(a) for a in args if isinstance(a, str))
                skip = any(s == "skip" for s in flat(setup))
                if not skip:
                    out.append(dict(name=name, dir=os.path.relpath(d, TESTS), code=(codes or [0])[0], opts=opts, kind=kind))
        env = Env(test=test, **hows, exit_code=lambda n: ("exit", n), skip="skip")
        try:
            exec(compile(open(f).read(), f, "exec"), env)
        except Exception as e:
            print("cannot read", f, e, file=sys.stderr)
    return out


def flat(x):
    if isinstance(x, list):
        for y in x:
            yield from flat(y)
    else:
        yield x


def source(t):
    for ext in (".hs", ".lhs"):
        p = os.path.join(TESTS, t["dir"], t["name"] + ext)
        if os.path.exists(p):
            return p


# shsc's programs reserve large stacks, so the collector limits them instead.
ENV = dict(os.environ, GC_MAXIMUM_HEAP_SIZE="1500000000")


def limits(mb):
    # Some tests use up all memory on purpose.
    def f():
        if mb:
            resource.setrlimit(resource.RLIMIT_DATA, (mb << 20, mb << 20))
        resource.setrlimit(resource.RLIMIT_FSIZE, (64 << 20, 64 << 20))
        resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
    return f


def plain(t):
    """No language extensions, no flags that change what the program means
    and no modules of GHC's own."""
    s = open(source(t), errors="replace").read()
    exts = set()
    for m in re.findall(r"\{-#\s*LANGUAGE\s+(.*?)#-\}", s, re.S | re.I):
        exts |= {x.strip() for x in m.split(",")}
    for m in re.findall(r"\{-#\s*OPTIONS(?:_GHC)?\s+(.*?)#-\}", s, re.S | re.I):
        exts |= set(re.findall(r"-X(\w+)|(-fglasgow-exts)|(-cpp)", m))
    if re.search(r"-fdefer-type-errors|-fenable-rewrite-rules|-main-is", s):
        return False
    ghc = re.search(r"^>?\s*import\s+(safe\s+|qualified\s+|\{-#.*?#-\}\s*)*\"?GHC\.", s, re.M)
    return not exts - {"Haskell98", "Haskell2010", ""} and not ghc


def execute(t, exe, cwd):
    stdin = os.path.join(TESTS, t["dir"], t["name"] + ".stdin")
    with open(stdin if os.path.exists(stdin) else os.devnull, "rb") as i:
        try:
            r = subprocess.run([exe], stdin=i, cwd=cwd, capture_output=True, timeout=10, env=ENV,
                               preexec_fn=limits(1500 if exe.endswith("ghc.exe") else None))
        except subprocess.TimeoutExpired:
            return None, b"timeout"
    return (r.returncode, r.stdout), r.stderr


def expected(t):
    base = os.path.join(TESTS, t["dir"], t["name"] + ".stdout")
    for p in (base + "-ws-64", base):
        if os.path.exists(p):
            return open(p, "rb").read()
    return b""


def norm(b):
    return b.decode("utf-8", "replace").split()


def same(t, r):
    return r is not None and r[0] == t["code"] and norm(r[1]) == norm(expected(t))


def workdir(t, tmp):
    # Tests may read or write files next to them.
    d = os.path.join(tmp, t["dir"].replace("/", "_") + "_" + t["name"])
    os.makedirs(d)
    for f in os.listdir(os.path.join(TESTS, t["dir"])):
        p = os.path.join(TESTS, t["dir"], f)
        if os.path.isfile(p) and os.path.getsize(p) < 1 << 20:
            shutil.copy(p, d)
    return d


def choose(t, tmp):
    src = source(t)
    if not src or t["opts"].strip():
        return "options" if src else "no source"
    d = workdir(t, tmp)
    exe = os.path.join(d, "ghc.exe")
    cmd = [GHC, "-v0", "-XHaskell2010", "-O0", "-hide-all-packages"]
    for p in ("base", "array", "containers"):
        cmd += ["-package", p]
    try:
        r = subprocess.run(cmd + ["-o", exe, os.path.basename(src)], cwd=d, capture_output=True, timeout=60,
                           preexec_fn=limits(3000))
        if r.returncode:
            return "not Haskell 2010"
        ran, _ = execute(t, exe, d)
        return "" if same(t, ran) else "GHC output differs"
    except subprocess.TimeoutExpired:
        return "GHC too slow"
    finally:
        shutil.rmtree(d, ignore_errors=True)


def check(t, tmp):
    d = workdir(t, tmp)
    try:
        exe = os.path.join(d, "shsc.exe")
        src = os.path.basename(source(t))
        try:
            r = subprocess.run([SHSC, "build", *FLAGS, src, "-o", exe], cwd=d, capture_output=True, timeout=60)
        except subprocess.TimeoutExpired:
            return "compile", "timeout"
        if r.returncode:
            return "compile", r.stderr.decode("utf-8", "replace")
        ran, err = execute(t, exe, d)
        if ran is None:
            return "timeout", ""
        if not same(t, ran):
            what = "exit %s, wanted %s; " % (ran[0], t["code"]) if ran[0] != t["code"] else ""
            return "run", what + err.decode("utf-8", "replace")[:300] + "\n" + ran[1].decode("utf-8", "replace")[:300]
        return "ok", ""
    finally:
        shutil.rmtree(d, ignore_errors=True)


def accepts(t, tmp):
    d = workdir(t, tmp)
    try:
        flags = [o for o in t["opts"].split() if o.startswith("-X")]
        r = subprocess.run([SHSC, "dump", "types", *flags, os.path.basename(source(t))], cwd=d, capture_output=True, timeout=60)
        msg = r.stderr.decode("utf-8", "replace")
        if r.returncode not in (0, 1):
            return "crash", msg[-300:]
        if t["kind"] == "compile":
            return ("ok", "") if r.returncode == 0 else ("compile", msg)
        return ("accepted", "") if r.returncode == 0 else ("ok", "")
    except subprocess.TimeoutExpired:
        return "crash", "timeout"
    finally:
        shutil.rmtree(d, ignore_errors=True)


def directories(dirs):
    ts = [t for t in tests(("compile_and_run", "compile", "compile_fail")) if t["dir"].split("/")[0] in dirs and source(t)]
    ts = [t for t in ts if all(o.startswith(("-X", "-W", "-w", "-O", "-v0")) for o in t["opts"].split())]
    done = every(lambda t, tmp: (check if t["kind"] == "compile_and_run" else accepts)(t, tmp), ts)
    for d in dirs:
        for kind in ("compile_and_run", "compile", "compile_fail"):
            some = [(t, r) for t, r in done if t["dir"].split("/")[0] == d and t["kind"] == kind]
            good = sum(r[0] == "ok" for _, r in some)
            if some:
                print("== %s %s: %d of %d" % (d, kind, good, len(some)))
            for t, (r, msg) in some:
                if r != "ok":
                    print("%-8s %s: %s" % (r, t["name"], msg.strip().replace("\n", " | ")[:200]))


def every(f, ts):
    with tempfile.TemporaryDirectory() as tmp, cf.ThreadPoolExecutor(JOBS) as ex:
        return list(zip(ts, ex.map(lambda t: f(t, tmp), ts)))


def main():
    if sys.argv[1:2] == ["select"]:
        ts = tests()
        done = every(choose, ts)
        good = [t for t, r in done if not r]
        for t in good:
            del t["opts"]
            t["plain"] = plain(t)
        os.makedirs(os.path.dirname(LIST), exist_ok=True)
        json.dump(good, open(LIST, "w"), indent=0)
        why = {}
        for _, r in done:
            why[r or "selected"] = why.get(r or "selected", 0) + 1
        print(len(ts), "compile_and_run tests:", why)
        return
    if sys.argv[1:2] == ["dir"]:
        return directories(sys.argv[2:])
    names = set(sys.argv[2:])
    everything = sys.argv[1] == "all"
    ts = [t for t in json.load(open(LIST)) if (t["name"] in names if names else everything or t["plain"])]
    done = every(check, ts)
    count = {}
    for t, (r, _) in done:
        count[r] = count.get(r, 0) + 1
    for t, (r, msg) in done:
        if r != "ok":
            print("%-8s %s/%s: %s" % (r, t["dir"], t["name"], msg if names else msg.strip().replace("\n", " | ")[:220]))
    print("%d of %d pass  %s" % (count.get("ok", 0), len(ts), count))
    sys.exit(count.get("ok", 0) != len(ts))


main()
