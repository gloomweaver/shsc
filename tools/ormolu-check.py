#!/usr/bin/env python3
"""Compares `shsc fmt` with Ormolu.

  ormolu-check.py [-v NAME] FILE|FOLDER...

ORMOLU names the program (0.9 is what the rules were taken from). Its output is kept
in CACHE, by the hash of the input, since it is slow. Prints how many files come out
the same, how many lines differ, and the smallest differences; -v shows one file's.
"""
import concurrent.futures as cf, difflib, hashlib, os, re, subprocess as sp, sys
ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
SHSC = os.environ.get("SHSC", ROOT + "/target/release/shsc")
ORMOLU = os.environ.get("ORMOLU", os.path.expanduser("~/ref/ormolu-bin/ormolu"))
CACHE = os.environ.get("CACHE", os.path.expanduser("~/.cache/ormolu-check"))
os.makedirs(CACHE, exist_ok=True)

def ormolu(f):
    src = open(f, "rb").read()
    c = os.path.join(CACHE, hashlib.sha256(src).hexdigest())
    if not os.path.exists(c):
        try: r = sp.run([ORMOLU, "--no-cabal", f], capture_output=True, timeout=120)
        except sp.TimeoutExpired: return None
        open(c, "wb").write(b"0" + r.stdout if r.returncode == 0 else b"1" + r.stderr)
    b = open(c, "rb").read()
    return b[1:].decode("utf8", "replace") if b[:1] == b"0" else None

def one(f):
    want = ormolu(f)
    if want is None: return f, "ormolu refuses", 0, 0, ""
    r = sp.run([SHSC, "fmt", "-"], stdin=open(f, "rb"), capture_output=True)
    if r.returncode: return f, "shsc refuses", 0, 0, r.stderr.decode("utf8", "replace").strip()
    # On purpose: comments are never rewritten, and Ormolu puts a backslash into some.
    want = re.sub(r"(-- |\{- ?)\\([$*^|])", r"\1\2", want)
    got = r.stdout.decode()
    if got == want: return f, "same", len(want.splitlines()), 0, ""
    d = list(difflib.unified_diff(want.splitlines(), got.splitlines(), "ormolu", "shsc", lineterm="", n=2))
    n = sum(l[0] in "+-" for l in d[2:])
    return f, "differs", len(want.splitlines()), n, "\n".join(d[2:])

args = sys.argv[1:]
show = None
if args[:1] == ["-v"]: show, args = args[1], args[2:]
files = []
for a in args:
    if os.path.isfile(a): files.append(a)
    for d, _, fs in os.walk(a): files += [os.path.join(d, f) for f in fs if f.endswith(".hs")]
with cf.ThreadPoolExecutor(int(os.environ.get("JOBS", "8"))) as ex: rs = list(ex.map(one, sorted(files)))
if show:
    for r in rs:
        if show in r[0]: print(r[0], r[1]); print(r[4])
    sys.exit()
for k in ["same", "differs", "shsc refuses", "ormolu refuses"]: print("%6d %s" % (sum(r[1] == k for r in rs), k))
both = [r for r in rs if r[1] in ("same", "differs")]
lines, off = sum(r[2] for r in both), sum(r[3] for r in both)
print("%6d of %d lines differ (%.2f%%)" % (off, lines, 100 * off / max(lines, 1)))
for r in sorted((r for r in rs if r[1] == "differs"), key=lambda r: r[3])[:int(os.environ.get("SHOW", "0"))]:
    print("=====", r[0], r[3]); print("\n".join(r[4].splitlines()[:30]))
why = {}
for r in rs:
    if r[1] == "shsc refuses": why.setdefault(r[4].split(": ")[-1][:110], []).append(r[0])
for w, l in sorted(why.items(), key=lambda x: -len(x[1]))[:15]: print("%5d %s  (%s)" % (len(l), w, l[0]))
